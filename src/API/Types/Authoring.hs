{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

module API.Types.Authoring where

import API.JsonOptions (Stripped (..), parseClosed)
import Control.Lens ((%~), (&), (.~), (?~), (^.))
import Control.Monad (when)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, explicitParseFieldMaybe)
import Data.Bifunctor (bimap, first)
import Data.Either (fromLeft, partitionEithers)
import Data.Foldable (traverse_)
import qualified Data.HashMap.Strict.InsOrd as InsOrdHashMap
import Data.Indexing (repeated)
import Data.JournalFile (Source)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe, isJust, maybeToList)
import Data.OpenApi (NamedSchema (..), Referenced (..), Schema, ToSchema (..), declareSchema, declareSchemaRef, description, properties, required, schema)
import Data.Proxy (Proxy (..))
import Data.Scientific (toBoundedInteger, toRealFloat)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import Database.ActivityEntry (ActivityEntry, EntryKind (..), EntryText (..), kindName, readEntry)
import Database.Author (
    ActivityText (..),
    AmountFrom (..),
    AuthoredActivity (..),
    AuthoredExchange (..),
    AuthoredLine (..),
    AuthoredPrice (..),
    AuthoredProduct (..),
    AuthoredProducts,
    ExchangeEdit (..),
    ExchangeSelector (..),
    FlowEdit (..),
    FlowRef (..),
    SpreadEdit (..),
    StatedProduct (..),
    oneProduct,
    readProducts,
 )
import GHC.Generics
import SubstanceRegistry (CASNumber, Cas (..), casDefectText, readCas)
import Types (
    AllocationProperty (..),
    BioDirection (..),
    BlockKey,
    Compartment (..),
    NamedSubcompartment,
    Parameter (..),
    ParameterDefinition (..),
    StatedAmount,
    UUID,
    Uncertainty,
    locationCode,
    nonBlankText,
    parseMedium,
    propertyName,
    readExchangeLocation,
    readSubcompartment,
    unknownMedium,
 )

{- | Request for delete-by-selection. Two exclusive selection modes: the
filter fields select the whole matching set (pagination ignored), or @dsqIds@
names the set exactly – the filter fields must then be absent. @dsqKeep@
spares selected process ids and @dsqExtra@ adds ones the selection missed.
Process ids are the canonical @activityUUID_productUUID@ strings the UI/CLI
carry, not matrix indices.
-}

{- | One technosphere input: a product this activity consumes, named by the
process that supplies it.

@tiProvider@ is a @process_id@ (@activityUUID_productUUID@, or a bare activity
UUID when that activity has a single product) – the same currency the read
endpoints hand out. The flow follows from the supplier, so it is never stated
separately. @tiUnit@ defaults to the supplier's own reference unit; stating
another one is allowed as long as it converts.
-}
data TechInputAPI = TechInputAPI
    { tiProvider :: Text
    , tiAmount :: Double
    , tiUnit :: Maybe Text
    , tiComment :: Maybe Text
    , tiSpread :: Maybe Uncertainty
    -- ^ The distribution of the amount, in the numbers of the amount as stated
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped TechInputAPI)

{- | One biosphere exchange: a resource taken from the environment or an
emission released into it.

Either @beFlow@ names a flow by its identifier, or @beName@ with
@beCompartment@ and @beUnit@ names one in words, which reaches the flow the
vocabulary already declares under them and introduces one only when nothing
answers to them. Giving both is refused rather than guessed at. A biosphere
amount is never converted, so an exchange states its amount in the flow's own
unit.
-}
data BioExchangeAPI = BioExchangeAPI
    { beFlow :: Maybe Text
    , beName :: Maybe Text
    , beCompartment :: Maybe Text
    , beSubCompartment :: Maybe Text
    , beDirection :: Text
    -- ^ @resource@ (taken from the environment) or @emission@ (released into it)
    , beAmount :: Double
    , beUnit :: Maybe Text
    , beComment :: Maybe Text
    , beSpread :: Maybe Uncertainty
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped BioExchangeAPI)

{- | One waste output: a residue this activity hands to a treatment process.
@woProvider@ names that treatment process, exactly as a technosphere input
names its producer.
-}
data WasteOutputAPI = WasteOutputAPI
    { woProvider :: Text
    , woAmount :: Double
    , woUnit :: Maybe Text
    , woComment :: Maybe Text
    , woSpread :: Maybe Uncertainty
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped WasteOutputAPI)

-- | A price in the currency @unit@, for one @per@ of the product, or for one of the unit it is counted in.
data PriceInput = PriceInput
    { puAmount :: Double
    , puUnit :: Text
    , puPer :: Maybe Text
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped PriceInput)

-- | Closed, as every field of a product is: a mass under a misspelt name would be read as none stated.
instance FromJSON PriceInput where
    parseJSON = parseClosed

{- | One product of a process, its masses per unit of the product. A @share@,
in percent, counts only when the process is shared by shares.
-}
data ProductInput = ProductInput
    { pdName :: Text
    , pdAmount :: Double
    , pdUnit :: Text
    , pdPrice :: Maybe PriceInput
    , pdWetMass :: Maybe StatedAmount
    , pdDryMass :: Maybe StatedAmount
    , pdShare :: Maybe Double
    }
    deriving (Generic)
    deriving (ToJSON) via (Stripped ProductInput)

-- | A mass is read closed too, here alone: one stated per tonne would count as per unit of the product.
instance FromJSON ProductInput where
    parseJSON value = parseClosed value <* withObject "a product" (\o -> traverse_ (mass o) ["wetMass", "dryMass"]) value
      where
        mass :: Object -> Key -> Parser (Maybe StatedAmount)
        mass = explicitParseFieldMaybe parseClosed

instance ToSchema ProductInput where
    declareNamedSchema _ =
        (schema . description ?~ "One product of a process. Its wetMass and dryMass are those of one unit of the product. Its share is a percentage, and counts only when the process is shared by shares.")
            <$> declareNamedSchema (Proxy :: Proxy (Stripped ProductInput))

-- | Every product a process makes, and what it is shared by between them.
data ProductsInput = ProductsInput
    { piProducts :: [ProductInput]
    , piSharedBy :: Maybe BlockKey
    }
    deriving (Generic)
    deriving (ToJSON) via (Stripped ProductsInput)

instance FromJSON ProductsInput where
    parseJSON = parseClosed

instance ToSchema ProductsInput where
    declareNamedSchema _ = do
        named <- declareNamedSchema (Proxy :: Proxy (Stripped ProductsInput))
        pure (named & schema . description ?~ "Every product the process makes from now on, in place of those it makes, and what it is shared by between them: sharedBy is for two products or more. In an edit, setProducts goes alone, with no other change beside it: only a note and a source. A price or a mass left out of a product already made stays as it was, and a product left out is no longer made.")

{- | What a process makes, in one of the two forms a client may state it: its
one product by its name, its amount and its unit, or its products as a list.
The fields sit among those of the process.
-}
data MadeInput = MakesOne Text Double Text | Makes ProductsInput

instance ToJSON MadeInput where
    toJSON = \case
        MakesOne name amount unit -> object ["productName" .= name, "productAmount" .= amount, "productUnit" .= unit]
        Makes made -> object (("products" .= piProducts made) : ["sharedBy" .= key | Just key <- [piSharedBy made]])

-- | A field left null is one left out, so that a client may send every field it knows.
parseMade :: Object -> Parser MadeInput
parseMade o
    | alone && stated "products" = fail "products is given beside productName, productAmount or productUnit: state one form or the other"
    | not (alone || stated "products") = fail "no product is given: state productName, productAmount and productUnit, or products"
    | not alone = Makes <$> (ProductsInput <$> o .: "products" <*> o .:? "sharedBy")
    | otherwise = madeOne <$> o .: "productName" <*> o .: "productAmount" <*> o .: "productUnit" <*> o .:? "sharedBy"
  where
    stated :: Key -> Bool
    stated field = maybe False (/= Null) (KM.lookup field o)

    alone :: Bool
    alone = any stated ["productName", "productAmount", "productUnit"]

-- | One product by its name, amount and unit. With a key to share it by, both are kept, for the refusal that says why they do not go together.
madeOne :: Text -> Double -> Text -> Maybe BlockKey -> MadeInput
madeOne name amount unit = maybe (MakesOne name amount unit) (Makes . ProductsInput [ProductInput name amount unit Nothing Nothing Nothing Nothing] . Just)

-- | Nameless, so that its fields are read where they are written: in the process.
instance ToSchema MadeInput where
    declareNamedSchema _ = do
        text <- declareSchema (Proxy :: Proxy Text)
        number <- declareSchema (Proxy :: Proxy Double)
        list <- declareSchema (Proxy :: Proxy [ProductInput])
        key <- declareSchema (Proxy :: Proxy BlockKey)
        pure . NamedSchema Nothing $
            mempty
                & properties
                    .~ InsOrdHashMap.fromList
                        [ ("productName", said text ("The name of its one product. " <> oneForm))
                        , ("productAmount", said number ("The amount it makes of its one product. " <> oneForm))
                        , ("productUnit", said text ("The unit of its one product. " <> oneForm))
                        , ("products", said list ("Every product it makes, one or several. " <> oneForm))
                        , ("sharedBy", said key "What the process is shared by between its products: beside products, when it holds two or more, and only then.")
                        ]
      where
        said :: Schema -> Text -> Referenced Schema
        said field text = Inline (field & description ?~ text)

        oneForm :: Text
        oneForm = "State productName, productAmount and productUnit, or products: one form or the other, never both."

{- | An activity as a client writes it.

The inventory arrives as three lists rather than one tagged list, so a field
that makes sense for a supplier link cannot be sent on an emission and back
again. What it makes is one product or several, and never stated both ways.

Identity is not sent. It is minted from the name, the location, and the name
and unit of each product, so writing the same activity twice addresses the
same row instead of creating a second one.
-}
data ActivityInput = ActivityInput
    { aiName :: Text
    , aiLocation :: Text
    , aiDescription :: [Text]
    , aiDocumentation :: Maybe [EntryAPI]
    , aiClassifications :: Maybe [EntryAPI]
    , aiDates :: Maybe [EntryAPI]
    , aiEdition :: Maybe [EntryAPI]
    , aiQualityRating :: Maybe [EntryAPI]
    , aiMakes :: MadeInput
    , aiInputs :: [TechInputAPI]
    , aiBiosphere :: [BioExchangeAPI]
    , aiWasteOutputs :: [WasteOutputAPI]
    }
    deriving (Generic)

instance FromJSON ActivityInput where
    parseJSON = withObject "ActivityInput" $ \o ->
        ActivityInput
            <$> o .: "name"
            <*> o .: "location"
            <*> o .: "description"
            <*> o .:? "documentation"
            <*> o .:? "classifications"
            <*> o .:? "dates"
            <*> o .:? "edition"
            <*> o .:? "qualityRating"
            <*> parseMade o
            <*> o .: "inputs"
            <*> o .: "biosphere"
            <*> o .: "wasteOutputs"

instance ToJSON ActivityInput where
    toJSON ai = case (toJSON (Stripped ai), toJSON (aiMakes ai)) of
        (Object fields, Object made) -> Object (KM.delete "makes" fields <> made)
        (other, _) -> other

instance ToSchema ActivityInput where
    declareNamedSchema _ = do
        named <- declareNamedSchema (Proxy :: Proxy (Stripped ActivityInput))
        made <- declareSchema (Proxy :: Proxy MadeInput)
        pure $
            named
                & schema . properties %~ ((<> made ^. properties) . InsOrdHashMap.delete "makes")
                & schema . required %~ filter (/= "makes")

{- | One value a process states about itself, in a list of them: a section of
its documentation by its label, a classification by its system, a date
(@created@, @lastRevised@, @stated@), a value of its edition
(@referenceYear@, @validUntil@, @version@), or a criterion of its quality
rating (@inventoryValues.precision@, @2.5@, or @includedDatasets.precision@,
@not applicable@). Null erases it; a value the list does not name stays.
-}
data EntryAPI = EntryAPI
    { eyName :: Text
    , eyValue :: Maybe Text
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped EntryAPI)

{- | The value has to be there, null included: one left out by mistake would
erase what it names. A year, or a rating, may come as a number.
-}
instance FromJSON EntryAPI where
    parseJSON = withObject "EntryAPI" $ \o -> EntryAPI <$> o .: "name" <*> (o .: "value" >>= stated)
      where
        stated :: Value -> Parser (Maybe Text)
        stated = \case
            Null -> pure Nothing
            Number n -> pure (Just (T.pack (maybe (show (toRealFloat n :: Double)) show (toBoundedInteger n :: Maybe Int))))
            other -> Just <$> parseJSON other

-- | A batch of activities to write, and why, if the author says.
data ActivityWriteRequest = ActivityWriteRequest
    { awrActivities :: [ActivityInput]
    , awrNote :: Maybe Text
    , awrSource :: Maybe Source
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ActivityWriteRequest)

{- | What a write produced: the process ids now addressable, whether they
survive an unload, and everything the engine wants the author to know but did
not refuse over.
-}
data ActivityWriteResponse = ActivityWriteResponse
    { awpWritten :: [Text]
    -- ^ Every product of a process of several among them, in the order of the request.
    , awpWholeProcesses :: [WholeWritten]
    -- ^ The processes of several products it wrote, in the order of the request.
    , awpTransient :: Bool
    {- ^ True when the write lives in memory only, because the database is one
    the engine reads from configuration rather than owns.
    -}
    , awpWarnings :: [Text]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ActivityWriteResponse)

-- | A process of several products just written: the identifier of the whole, and the process of each product.
data WholeWritten = WholeWritten
    { wwrProcessId :: Text
    , wwrProducts :: [Text]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped WholeWritten)

{- | Which lines of an inventory an edit addresses.

@esKind@ is @input@, @waste@ or @biosphere@: the first two name their provider
by process id, the third names its flow by identity. An input or a waste output
that names no provider is named by its flow instead, and by its location when
@esLocation@ is given. The product side – the
reference product, coproducts, a treatment's reference input – has no kind
here, because changing those changes what the activity /is/, not what it
consumes.

A selector naming several lines applies to all of them, and the answer says
how many. Naming none is refused: an edit that quietly did nothing reads
exactly like one that worked.
-}
data ExchangeSelectorAPI = ExchangeSelectorAPI
    { esKind :: Text
    , esProvider :: Maybe Text
    , esFlow :: Maybe Text
    , esLocation :: Maybe Text
    -- ^ For an input or a waste output named by its flow: the location the line states, "" for none; absent, any location.
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ExchangeSelectorAPI)

{- | The lines to restate, and the amount to restate them to. A line keeps its
distribution, which then spreads the new amount by the same factors, unless
@spread@ gives another one, in the numbers of the new amount, or
@removeSpread@ takes it away.
-}
data SetAmountAPI = SetAmountAPI
    { saSelect :: ExchangeSelectorAPI
    , saAmount :: Double
    , saSpread :: Maybe Uncertainty
    , saRemoveSpread :: Maybe Bool
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SetAmountAPI)

{- | The inputs to move to another supplier, linked or not, and that supplier's
process id, as an added input names it. Each line keeps its amount, unit,
formula, comment and pedigree.
-}
data SetSupplierAPI = SetSupplierAPI
    { ssSelect :: ExchangeSelectorAPI
    , ssProvider :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SetSupplierAPI)

{- | The lines to give a comment, and the comment; one left out, null or blank
takes away the comment they have. Lines with different comments are refused.
-}
data SetCommentAPI = SetCommentAPI
    { scmSelect :: ExchangeSelectorAPI
    , scmComment :: Maybe Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SetCommentAPI)

-- | The lines to give a formula, and the formula, in Volca's language; none drops it and keeps the amount.
data SetFormulaAPI = SetFormulaAPI
    { sfSelect :: ExchangeSelectorAPI
    , sfFormula :: Maybe Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SetFormulaAPI)

{- | The price of a product output, named by its flow, in the currency given;
none removes it. A product is the one line of the product side an edit
reaches, and only for its price.
-}
data SetPriceAPI = SetPriceAPI
    { sprProduct :: Text
    , sprPrice :: Maybe StatedAmount
    }
    deriving (Generic)
    deriving (ToJSON) via (Stripped SetPriceAPI)

instance FromJSON SetPriceAPI where
    parseJSON = perUnitOfProduct "price" "a price set here is for one unit of the product, as its line counts it: to give a price per another unit, edit this process alone, with setProducts"

instance ToSchema SetPriceAPI where
    declareNamedSchema _ =
        (schema . description ?~ "The price to give a product output, for one unit of the product; null or no price removes it. setProducts takes a price per another unit.")
            <$> declareNamedSchema (Proxy :: Proxy (Stripped SetPriceAPI))

{- | Read what a change states for one unit of a product. Closed, the element
and the amount it states: a field left unread would be another price or mass
stored, or the one there removed.
-}
perUnitOfProduct :: (Generic a, GFromJSON Zero (Rep a)) => Key -> String -> Value -> Parser a
perUnitOfProduct field perAnother value =
    parseClosed value <* withObject "a change to a product" (\o -> explicitParseFieldMaybe stated o field) value
  where
    stated :: Value -> Parser StatedAmount
    stated amount = withObject "an amount" (\fields -> when (KM.member "per" fields) (fail perAnother)) amount *> parseClosed amount

{- | The dry mass of one unit of a product output, named by its flow, in a unit
of mass; none removes it. What a @dry mass@ key divides a block on.
-}
data SetDryMassAPI = SetDryMassAPI
    { sdmProduct :: Text
    , sdmDryMass :: Maybe StatedAmount
    }
    deriving (Generic)
    deriving (ToJSON) via (Stripped SetDryMassAPI)

instance FromJSON SetDryMassAPI where
    parseJSON = perUnitOfProduct "dryMass" "a dry mass set here is for one unit of the product, as its line counts it"

instance ToSchema SetDryMassAPI where
    declareNamedSchema _ =
        (schema . description ?~ "The dry mass to give a product output, for one unit of the product; null or no dryMass removes it.")
            <$> declareNamedSchema (Proxy :: Proxy (Stripped SetDryMassAPI))

{- | The wet mass of one unit of a product output, named by its flow, in a unit
of mass; none removes it. What a @wet mass@ key divides a block on: on a
product in litres or cubic metres it is the product's density, and it is
weighed before the line's own amount.
-}
data SetWetMassAPI = SetWetMassAPI
    { swmProduct :: Text
    , swmWetMass :: Maybe StatedAmount
    }
    deriving (Generic)
    deriving (ToJSON) via (Stripped SetWetMassAPI)

instance FromJSON SetWetMassAPI where
    parseJSON = perUnitOfProduct "wetMass" "a wet mass set here is for one unit of the product, as its line counts it"

instance ToSchema SetWetMassAPI where
    declareNamedSchema _ =
        (schema . description ?~ "The wet mass to give a product output, for one unit of the product; null or no wetMass removes it.")
            <$> declareNamedSchema (Proxy :: Proxy (Stripped SetWetMassAPI))

{- | A parameter of the activity to add, or to replace under the same spelling:
a value, or a formula in Volca's language whose value the engine computes.
-}
data SetParameterAPI = SetParameterAPI
    { spName :: Text
    , spValue :: Maybe Double
    , spFormula :: Maybe Text
    , spUnit :: Maybe Text
    , spDescription :: Maybe Text
    , spUncertainty :: Maybe Uncertainty -- An input parameter's only
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SetParameterAPI)

{- | Changes to one activity: lines to drop, lines to restate, lines to add,
the texts to restate, and its parameters.

Lists rather than one tagged list, for the reason 'ActivityInput' has
three: what makes sense on an addition cannot be sent on a removal and back
again. They apply in one order: removals, parameters set, amounts, formulas,
prices, dry masses, wet masses, comments, suppliers, additions, texts,
parameters removed. So an edit that drops one supplier and adds another is never
ambiguous about which happened first, a line that moves to another supplier is
named by the one it had, a formula reads the parameters set beside it, and a
parameter is removed once the formulas set here have stopped reading it. A parameter set is replaced whole: a unit,
description or uncertainty left out is dropped.

Once every change is in, each line whose formula no longer gives its amount
takes the formula's value, and the answer lists those lines.

A text left unstated stays as it is. A description of no paragraphs clears it.
A documentation section, a classification, a date, a year or a rating stays unless it is
listed, and null erases it.

Added lines are resolved exactly as written ones are – same provider lookup,
same unit rules – because an inventory should not be able to tell how a line
got there.
-}
data ExchangeEditRequest = ExchangeEditRequest
    { eerRemove :: [ExchangeSelectorAPI]
    , eerSetAmounts :: [SetAmountAPI]
    , eerAddInputs :: [TechInputAPI]
    , eerAddBiosphere :: [BioExchangeAPI]
    , eerAddWasteOutputs :: [WasteOutputAPI]
    , eerSetName :: Maybe Text
    , eerSetLocation :: Maybe Text
    , eerSetDescription :: Maybe [Text]
    , eerSetDocumentation :: [EntryAPI]
    , eerSetClassifications :: [EntryAPI]
    , eerSetDates :: [EntryAPI]
    , eerSetEdition :: [EntryAPI]
    , eerSetQualityRating :: [EntryAPI]
    , eerSetParameters :: [SetParameterAPI]
    , eerSetFormulas :: [SetFormulaAPI]
    , eerSetPrices :: [SetPriceAPI]
    , eerSetDryMasses :: [SetDryMassAPI]
    , eerSetWetMasses :: [SetWetMassAPI]
    , eerSetSuppliers :: [SetSupplierAPI]
    , eerSetComments :: [SetCommentAPI]
    , eerRemoveParameters :: [Text]
    , eerSetProducts :: Maybe ProductsInput
    -- ^ Other products, or another way to share the process between them: alone, or refused
    , eerNote :: Maybe Text
    -- ^ Why the change was made, kept in the database's history
    , eerSource :: Maybe Source
    -- ^ Where its figures come from, kept beside the reason
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped ExchangeEditRequest)

{- | A list left unstated is a list of nothing – a document that only removes
a line should not have to say four times that it does nothing else. The
assistant tool already reads its arguments this way.
-}
instance FromJSON ExchangeEditRequest where
    parseJSON = withObject "ExchangeEditRequest" $ \o ->
        ExchangeEditRequest
            <$> o .:? "remove" .!= []
            <*> o .:? "setAmounts" .!= []
            <*> o .:? "addInputs" .!= []
            <*> o .:? "addBiosphere" .!= []
            <*> o .:? "addWasteOutputs" .!= []
            <*> o .:? "setName"
            <*> o .:? "setLocation"
            <*> o .:? "setDescription"
            <*> o .:? "setDocumentation" .!= []
            <*> o .:? "setClassifications" .!= []
            <*> o .:? "setDates" .!= []
            <*> o .:? "setEdition" .!= []
            <*> o .:? "setQualityRating" .!= []
            <*> o .:? "setParameters" .!= []
            <*> o .:? "setFormulas" .!= []
            <*> o .:? "setPrices" .!= []
            <*> o .:? "setDryMasses" .!= []
            <*> o .:? "setWetMasses" .!= []
            <*> o .:? "setSuppliers" .!= []
            <*> o .:? "setComments" .!= []
            <*> o .:? "removeParameters" .!= []
            <*> o .:? "setProducts"
            <*> o .:? "note"
            <*> o .:? "source"

{- | What an inventory edit produced: one count per selector, in the order the
selectors were stated. A caller that meant to drop one line and reads three
learns it here, rather than from a score that moved more than it should have.
-}
data ExchangeEditResponse = ExchangeEditResponse
    { eepRemoved :: [Int]
    , eepAmountsSet :: [Int]
    , eepAdded :: Int
    , eepTextsSet :: [Text]
    -- ^ The texts rewritten: @name@, @location@, @description@, or a kind of entry and its name, @documentation: Technology@.
    , eepFormulasSet :: [Int]
    , eepPricesSet :: [Int]
    , eepDryMassesSet :: [Int]
    , eepWetMassesSet :: [Int]
    , eepSuppliersSet :: [Int]
    , eepCommentsSet :: [Int]
    , eepParametersSet :: [Text]
    , eepParametersRemoved :: [Text]
    , eepRestated :: [RestatedLineAPI]
    -- ^ The lines whose amounts followed their formulas once the edits were in.
    , eepProducts :: [Text]
    -- ^ The process of each product the process now makes, in the order stated; none unless its products were given.
    , eepTransient :: Bool
    -- ^ True when the edit lives in memory only and an unload would undo it.
    , eepWarnings :: [Text]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ExchangeEditResponse)

-- | A line by its position among the activity's exchanges, and the amount its formula moved it from and to.
data RestatedLineAPI = RestatedLineAPI
    { rsPosition :: Int
    , rsFrom :: Double
    , rsTo :: Double
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped RestatedLineAPI)

{- | Changes to several activities, made as one change: each edit is the body
'ExchangeEditRequest' reads, with the process it applies to beside its
fields, and the reason is given once for all of them. The products of a process
are not given here: that goes alone.
-}
data ActivitiesEditRequest = ActivitiesEditRequest
    { aqEdits :: [ActivityEditAPI]
    , aqNote :: Maybe Text
    -- ^ Why the change was made, kept in the database's history
    , aqSource :: Maybe Source
    -- ^ Where its figures come from, kept beside the reason
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped ActivitiesEditRequest)

instance FromJSON ActivitiesEditRequest where
    parseJSON = withObject "ActivitiesEditRequest" $ \o ->
        ActivitiesEditRequest <$> o .: "edits" <*> o .:? "note" <*> o .:? "source"

{- | A missing product and the activity chosen to supply it, wherever the
database asks for it without a supplier.
-}
data SupplyMissingRequest = SupplyMissingRequest
    { smrProduct :: Text
    , smrSupplierActivity :: Maybe Text
    -- ^ The supplier activity the inputs name, when they name one
    , smrProvider :: Text
    , smrNote :: Maybe Text
    -- ^ Why the change was made, kept in the database's history
    , smrSource :: Maybe Source
    -- ^ Where its figures come from, kept beside the reason
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SupplyMissingRequest)

-- | One activity's edit in a request that edits several.
data ActivityEditAPI = ActivityEditAPI
    { aeProcessId :: Text
    , aeEdit :: ExchangeEditRequest
    }

{- | The process id sits among the fields of the edit, as a caller writing one
edit per activity already has them. A reason and a source belong to the whole
request, so one given on an edit is refused rather than dropped.
-}
instance FromJSON ActivityEditAPI where
    parseJSON = withObject "ActivityEditAPI" $ \o -> do
        when (KM.member "note" o) (fail "a note is given once, beside \"edits\", for the whole change")
        when (KM.member "source" o) (fail "a source is given once, beside \"edits\", for the whole change")
        ActivityEditAPI <$> o .: "processId" <*> parseJSON (Object o)

instance ToJSON ActivityEditAPI where
    toJSON edit = case toJSON (aeEdit edit) of
        Object fields -> Object (KM.insert "processId" (toJSON (aeProcessId edit)) (KM.delete "source" (KM.delete "note" fields)))
        other -> other

instance ToSchema ActivityEditAPI where
    declareNamedSchema _ = do
        fields <- declareSchema (Proxy :: Proxy ExchangeEditRequest)
        processId <- declareSchemaRef (Proxy :: Proxy Text)
        pure $
            NamedSchema (Just "ActivityEditAPI") $
                fields
                    & properties %~ (InsOrdHashMap.insert "processId" processId . InsOrdHashMap.delete "setProducts" . InsOrdHashMap.delete "source" . InsOrdHashMap.delete "note")
                    & required %~ ("processId" :)

{- | What an edit of several activities produced: each activity's report, in
the order of the request, and once for all of them whether it was saved and
what the commit has to say.
-}
data ActivitiesEditResponse = ActivitiesEditResponse
    { aesEdited :: [ExchangeEditResponse]
    -- ^ Each with its own activity's warnings.
    , aesTransient :: Bool
    -- ^ True when the edits live in memory only and an unload would undo them.
    , aesWarnings :: [Text]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ActivitiesEditResponse)

-- ---------------------------------------------------------------------------
-- Wire → authoring input
-- ---------------------------------------------------------------------------

{- | Translate the request activities into authoring inputs. Shared by the
HTTP endpoints and the command line, which read the same JSON document.

What can fail here is only shape – a biosphere line that names its flow in
two ways at once or in none, a direction that is neither of the two, a flow
introduced without the unit that is part of its identity; every value is the
validator's to judge. Complaints accumulate across the whole batch and name
the activity they belong to, exactly as the validator's do, so a batch is
fixed in one round trip whichever layer refused it.
-}
toAuthoredActivities :: [ActivityInput] -> Either [Text] [AuthoredActivity]
toAuthoredActivities = toAuthoredActivitiesTyped (\_ _ _ -> FromCall)

{- | 'toAuthoredActivities', told who gave the amount of each line, by the
position of its activity in the batch, then its list and its position there.
Only the assistant tool says anything but the call: it alone can have asked the
person.
-}
toAuthoredActivitiesTyped :: (Int -> AddedList -> Int -> AmountFrom) -> [ActivityInput] -> Either [Text] [AuthoredActivity]
toAuthoredActivitiesTyped amountFrom inputs = case partitionEithers (zipWith (toAuthoredActivity . amountFrom) [0 ..] inputs) of
    ([], authored) -> Right authored
    (errs, _) -> Left (concat errs)

toAuthoredActivity :: (AddedList -> Int -> AmountFrom) -> ActivityInput -> Either [Text] AuthoredActivity
toAuthoredActivity amountFrom ai = case (makes, partitionEithers [(\exchange -> AuthoredLine exchange (amountFrom list i)) <$> line | ((list, i), line) <- statedLines ai], entries) of
    (Right products, ([], exchanges), Right stated) ->
        Right
            AuthoredActivity
                { aaName = aiName ai
                , aaLocation = aiLocation ai
                , aaDescription = aiDescription ai
                , aaProducts = products
                , aaExchanges = exchanges
                , aaEntries = stated
                }
    (products, (errs, _), stated) -> Left (map here (fromLeft [] products <> concat errs <> fromLeft [] stated))
  where
    makes :: Either [Text] AuthoredProducts
    makes = case aiMakes ai of
        MakesOne name amount unit -> Right (oneProduct name amount unit)
        Makes made -> toAuthoredProducts made
    entries :: Either [Text] [ActivityEntry]
    entries =
        toEntries
            [ (Documentation, fromMaybe [] (aiDocumentation ai))
            , (Classification, fromMaybe [] (aiClassifications ai))
            , (Dates, fromMaybe [] (aiDates ai))
            , (Editions, fromMaybe [] (aiEdition ai))
            , (QualityRatings, fromMaybe [] (aiQualityRating ai))
            ]
    here msg = aiName ai <> " {" <> aiLocation ai <> "}: " <> msg

toAuthoredProducts :: ProductsInput -> Either [Text] AuthoredProducts
toAuthoredProducts made = readProducts (piSharedBy made) (map stated (piProducts made))
  where
    stated :: ProductInput -> StatedProduct
    stated p =
        StatedProduct
            { spProduct =
                AuthoredProduct
                    { apName = pdName p
                    , apAmount = pdAmount p
                    , apUnit = pdUnit p
                    , apPrice = (\price -> AuthoredPrice{aqAmount = puAmount price, aqCurrency = puUnit price, aqPer = puPer price}) <$> pdPrice p
                    , apWetMass = pdWetMass p
                    , apDryMass = pdDryMass p
                    }
            , spShare = pdShare p
            }

{- | The entries these lists state, or everything wrong with them. One stated
twice is refused: the second would undo the first without a word.
-}
toEntries :: [(EntryKind, [EntryAPI])] -> Either [Text] [ActivityEntry]
toEntries lists = case (partitionEithers (map readEntry stated), repeated [(kindName (etKind e), T.strip (etName e)) | e <- stated]) of
    (([], entries), []) -> Right entries
    ((errs, _), twice) -> Left (errs <> ["the " <> kind <> " entry \"" <> name <> "\" is given twice" | (kind, name) <- twice])
  where
    stated :: [EntryText]
    stated = [EntryText kind (eyName e) (eyValue e) | (kind, list) <- lists, e <- list]

toTechInput :: TechInputAPI -> AuthoredExchange
toTechInput ti =
    AuthoredTechInput
        { atiProvider = tiProvider ti
        , atiAmount = tiAmount ti
        , atiUnit = tiUnit ti
        , atiComment = tiComment ti
        , atiSpread = tiSpread ti
        }

toWasteOutput :: WasteOutputAPI -> AuthoredExchange
toWasteOutput wo =
    AuthoredWasteOutput
        { awProvider = woProvider wo
        , awAmount = woAmount wo
        , awUnit = woUnit wo
        , awComment = woComment wo
        , awSpread = woSpread wo
        }

-- | One bad line can be bad both ways at once; both complaints travel.
toBio :: BioExchangeAPI -> Either [Text] AuthoredExchange
toBio be = case (bioFlowRef be, bioDirection (beDirection be)) of
    (Right flow, Right direction) ->
        Right
            AuthoredBio
                { abFlow = flow
                , abDirection = direction
                , abAmount = beAmount be
                , abUnit = beUnit be
                , abComment = beComment be
                , abSpread = beSpread be
                }
    (flow, direction) -> Left (leftList flow <> leftList direction)
  where
    leftList = either pure (const [])

{- | Translate an edit request into the changes the domain applies, in the
order the request lists them. Shared by the HTTP endpoint, the command line and
the assistant tool, which all read the same document.

What can fail here is only shape – a selector naming its provider where its
kind names a flow, a kind that is none of the three. Whether a selector reaches
anything is the domain's to judge, and its complaints accumulate the same way,
so a request is fixed in one round trip whichever layer refused it.
-}
toExchangeEdits :: ExchangeEditRequest -> Either [Text] [ExchangeEdit]
toExchangeEdits = toExchangeEditsTyped (\_ _ -> FromCall)

-- | What an edit of one process asks: other products, or changes to what it holds.
data ProcessChange = GivenProducts AuthoredProducts | ChangedLines [ExchangeEdit]

toProcessChange :: ExchangeEditRequest -> Either [Text] ProcessChange
toProcessChange = toProcessChangeTyped (\_ _ -> FromCall)

-- | 'toProcessChange', told who gave each amount, as 'toExchangeEditsTyped' is.
toProcessChangeTyped :: (AmountList -> Int -> AmountFrom) -> ExchangeEditRequest -> Either [Text] ProcessChange
toProcessChangeTyped amountFrom req = case eerSetProducts req of
    Nothing -> ChangedLines <$> toExchangeEditsTyped amountFrom req
    Just made -> case toExchangeEdits req{eerSetProducts = Nothing} of
        Right [] -> GivenProducts <$> toAuthoredProducts made
        Right (_ : _) -> Left [productsAlone]
        Left _ -> Left [productsAlone]

productsAlone :: Text
productsAlone = "setProducts goes alone"

-- | The lines an edit adds, each by its list and its position there, in the order they apply.
addedLines :: ExchangeEditRequest -> [((AddedList, Int), Either [Text] AuthoredExchange)]
addedLines req = placedLines (eerAddInputs req) (eerAddBiosphere req) (eerAddWasteOutputs req)

-- | The lines a new activity states, each by its list and its position there, in the order it lists them.
statedLines :: ActivityInput -> [((AddedList, Int), Either [Text] AuthoredExchange)]
statedLines ai = placedLines (aiInputs ai) (aiBiosphere ai) (aiWasteOutputs ai)

placedLines :: [TechInputAPI] -> [BioExchangeAPI] -> [WasteOutputAPI] -> [((AddedList, Int), Either [Text] AuthoredExchange)]
placedLines inputs bio waste =
    placed AddInputs (Right . toTechInput) inputs
        <> placed AddBiosphere toBio bio
        <> placed AddWasteOutputs (Right . toWasteOutput) waste
  where
    placed :: AddedList -> (line -> Either [Text] AuthoredExchange) -> [line] -> [((AddedList, Int), Either [Text] AuthoredExchange)]
    placed list translate = zipWith (\i line -> ((list, i), translate line)) [0 ..]

-- | A list of added lines, an edit's or a new activity's, each line of which may leave its amount to the person.
data AddedList = AddInputs | AddBiosphere | AddWasteOutputs
    deriving (Eq, Ord, Show, Enum, Bounded)

{- | A list of an edit whose lines carry an amount the person may type: a list
of added lines, or the amounts set on lines that exist. A new activity has only
the first kind, which is why 'toAuthoredActivitiesTyped' takes an 'AddedList'.
-}
data AmountList = Added AddedList | SetAmounts
    deriving (Eq, Ord, Show)

-- | The lines whose amount an edit sets, each by its position in @setAmounts@, with the lines it chooses.
setAmountLines :: ExchangeEditRequest -> [(Int, Either [Text] ExchangeSelector)]
setAmountLines req = zip [0 ..] (map (toSelector . saSelect) (eerSetAmounts req))

{- | 'toExchangeEdits', told who gave each amount added or set, by its list and
its position there. Only the assistant tool says anything but the call: it
alone can have asked the person.
-}
toExchangeEditsTyped :: (AmountList -> Int -> AmountFrom) -> ExchangeEditRequest -> Either [Text] [ExchangeEdit]
toExchangeEditsTyped amountFrom req = case partitionEithers stated of
    _ | isJust (eerSetProducts req) -> Left [productsAlone]
    ([], edits) -> Right edits
    (errs, _) -> Left (concat errs)
  where
    stated =
        map (fmap RemoveExchange . toSelector) (eerRemove req)
            <> map toSetParameter (eerSetParameters req)
            <> zipWith toSetAmount [0 ..] (eerSetAmounts req)
            <> map toSetFormula (eerSetFormulas req)
            <> map (\sp -> toSetProperty Price (sprProduct sp) (sprPrice sp)) (eerSetPrices req)
            <> map (\sd -> toSetProperty DryMass (sdmProduct sd) (sdmDryMass sd)) (eerSetDryMasses req)
            <> map (\sw -> toSetProperty WetMass (swmProduct sw) (swmWetMass sw)) (eerSetWetMasses req)
            <> map toSetComment (eerSetComments req)
            <> map toSetSupplier (eerSetSuppliers req)
            <> [(`AddExchange` amountFrom (Added list) i) <$> line | ((list, i), line) <- addedLines req]
            <> map (Right . SetText) texts
            <> either (pure . Left) (map (Right . SetText . ActivityStates)) entries
            <> map (Right . RemoveParameter) (eerRemoveParameters req)
    texts =
        concat
            [ ActivityName <$> maybeToList (eerSetName req)
            , ActivityLocation <$> maybeToList (eerSetLocation req)
            , ActivityDescription <$> maybeToList (eerSetDescription req)
            ]
    entries :: Either [Text] [ActivityEntry]
    entries =
        toEntries
            [ (Documentation, eerSetDocumentation req)
            , (Classification, eerSetClassifications req)
            , (Dates, eerSetDates req)
            , (Editions, eerSetEdition req)
            , (QualityRatings, eerSetQualityRating req)
            ]
    toSetAmount i sa = SetAmount <$> toSelector (saSelect sa) <*> pure (saAmount sa) <*> pure (amountFrom SetAmounts i) <*> spreadEdit sa
    spreadEdit sa = case (saSpread sa, saRemoveSpread sa) of
        (Just _, Just True) -> Left ["an amount set gives a distribution or removes it, not both"]
        (Just given, _) -> Right (ReplaceSpread given)
        (Nothing, Just True) -> Right RemoveSpread
        (Nothing, _) -> Right KeepSpread
    toSetFormula sf = flip SetFormula (sfFormula sf) <$> toSelector (sfSelect sf)
    toSetSupplier ss = flip SetSupplier (ssProvider ss) <$> toSelector (ssSelect ss)
    -- A blank comment is none already here, so that the history says it was removed.
    toSetComment sc = flip SetComment (nonBlankText =<< scmComment sc) <$> toSelector (scmSelect sc)
    toSetProperty prop named value = case UUID.fromText named of
        Just flow -> Right (SetProperty prop flow value)
        Nothing -> Left ["a " <> propertyName prop <> " names its product by flow identifier, not " <> named]

{- | Translate an edit of several activities, each as 'toExchangeEdits' does
one, every complaint naming the process it is about.
-}
toActivityEdits :: ActivitiesEditRequest -> Either [Text] (NonEmpty (Text, [ExchangeEdit]))
toActivityEdits = toActivityEditsTyped (\_ _ _ -> FromCall)

-- | 'toActivityEdits', told who gave each amount added or set, by the position of its edit in the request first.
toActivityEditsTyped :: (Int -> AmountList -> Int -> AmountFrom) -> ActivitiesEditRequest -> Either [Text] (NonEmpty (Text, [ExchangeEdit]))
toActivityEditsTyped amountFrom req = case partitionEithers (zipWith translate [0 ..] (aqEdits req)) of
    ([], edits) -> maybe (Left ["The request names no process: \"edits\" is empty."]) Right (NE.nonEmpty edits)
    (errs, _) -> Left (concat errs)
  where
    translate n edit = bimap (map ((aeProcessId edit <> ": ") <>)) (aeProcessId edit,) (toExchangeEditsTyped (amountFrom n) (aeEdit edit))

{- | A parameter states a value or a formula, never both: a calculated
parameter's value is what its formula gives, and an uncertainty spreads a
stated value alone.
-}
toSetParameter :: SetParameterAPI -> Either [Text] ExchangeEdit
toSetParameter = fmap (uncurry SetParameter) . toParameter

toParameter :: SetParameterAPI -> Either [Text] (Text, Parameter)
toParameter sp = (spName sp,) . definedBy <$> definition
  where
    definition = case (spValue sp, spFormula sp, spUncertainty sp) of
        (Just value, Nothing, uncertainty) -> Right (InputParameter value uncertainty)
        (Nothing, Just formula, Nothing) -> Right (CalculatedParameter formula Nothing)
        (Nothing, Just _, Just _) -> Left ["the parameter " <> spName sp <> " has a formula, so it takes no uncertainty"]
        (Just _, Just _, _) -> Left ["the parameter " <> spName sp <> " states a value and a formula: it takes one of them"]
        (Nothing, Nothing, _) -> Left ["the parameter " <> spName sp <> " states neither a value nor a formula"]
    definedBy defined =
        Parameter
            { parameterDefinition = defined
            , parameterUnit = spUnit sp
            , parameterDescription = fromMaybe "" (spDescription sp)
            }

{- | The parameters of a database to set, and the names of those to remove
after. A list left unstated is a list of nothing.
-}
data ParametersEditRequest = ParametersEditRequest
    { pqSetParameters :: [SetParameterAPI]
    , pqRemoveParameters :: [Text]
    , pqNote :: Maybe Text
    -- ^ Why the change was made, kept in the database's history
    , pqSource :: Maybe Source
    -- ^ Where its figures come from, kept beside the reason
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped ParametersEditRequest)

instance FromJSON ParametersEditRequest where
    parseJSON = withObject "ParametersEditRequest" $ \o ->
        ParametersEditRequest <$> o .:? "setParameters" .!= [] <*> o .:? "removeParameters" .!= [] <*> o .:? "note" <*> o .:? "source"

-- | What an edit of a database's parameters produced.
data ParametersEditResponse = ParametersEditResponse
    { prsParametersSet :: [Text]
    , prsParametersRemoved :: [Text]
    , prsRestatedProcesses :: [Text]
    -- ^ The processes whose amounts or parameter values followed, by process id.
    , prsTransient :: Bool
    , prsWarnings :: [Text]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ParametersEditResponse)

-- | The parameters to set, then the names to remove, as the domain takes them.
toParameterEdits :: ParametersEditRequest -> Either [Text] [(Text, Maybe Parameter)]
toParameterEdits req = case partitionEithers (map toParameter (pqSetParameters req)) of
    ([], set) -> Right (map (fmap Just) set <> map (,Nothing) (pqRemoveParameters req))
    (errs, _) -> Left (concat errs)

{- | The flows of a database to give a CAS number, and those to file at a
subcompartment. A list left unstated is a list of nothing.
-}
data FlowsEditRequest = FlowsEditRequest
    { fqSetCas :: [SetCasAPI]
    , fqSetSubcompartment :: [SetSubcompartmentAPI]
    , fqNote :: Maybe Text
    -- ^ Why the change was made, kept in the database's history
    , fqSource :: Maybe Source
    -- ^ Where the numbers come from, kept beside the reason
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped FlowsEditRequest)

instance FromJSON FlowsEditRequest where
    parseJSON = withObject "FlowsEditRequest" $ \o ->
        FlowsEditRequest <$> o .:? "setCas" .!= [] <*> o .:? "setSubcompartment" .!= [] <*> o .:? "note" <*> o .:? "source"

{- | The subcompartment to file one resource that states none at, for every
process that exchanges it: a subcompartment where the database files a
resource of the same name and unit, which then takes the exchanges.
-}
data SetSubcompartmentAPI = SetSubcompartmentAPI
    { ssFlow :: Text
    , ssSubcompartment :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SetSubcompartmentAPI)

-- | The CAS number of one flow, for every process that exchanges it.
data SetCasAPI = SetCasAPI
    { stFlow :: Text
    , stCas :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SetCasAPI)

-- | What an edit of a database's flows produced: the flows whose CAS number or subcompartment changed, and those that already had it.
data FlowsEditResponse = FlowsEditResponse
    { fosCasSet :: [Text]
    , fosCasUnchanged :: [Text]
    , fosSubcompartmentSet :: [Text]
    , fosSubcompartmentUnchanged :: [Text]
    , fosModelMoved :: Int
    -- ^ The exchanges that went to the flow filed there in the processes a model computes
    , fosTransient :: Bool
    , fosWarnings :: [Text]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped FlowsEditResponse)

-- | The corrections to make, as the domain takes them, or everything wrong with what was sent.
toFlowEdits :: FlowsEditRequest -> Either [Text] [FlowEdit]
toFlowEdits req = case partitionEithers (map toCas (fqSetCas req) <> map toSub (fqSetSubcompartment req)) of
    ([], edits) -> Right edits
    (errs, _) -> Left errs
  where
    toCas :: SetCasAPI -> Either Text FlowEdit
    toCas asked = SetCas <$> flowNamed (stFlow asked) <*> numberOf (stCas asked)

    toSub :: SetSubcompartmentAPI -> Either Text FlowEdit
    toSub asked = SetSubcompartment <$> flowNamed (ssFlow asked) <*> subOf (ssSubcompartment asked)

    subOf :: Text -> Either Text NamedSubcompartment
    subOf stated = maybe (Left ("not a subcompartment: \"" <> stated <> "\" names the whole medium; give the subcompartment to file the flow at")) Right (readSubcompartment stated)

    flowNamed :: Text -> Either Text UUID
    flowNamed flow = maybe (Left ("not a flow identifier: " <> flow)) Right (UUID.fromText flow)

    numberOf :: Text -> Either Text CASNumber
    numberOf stated = case readCas stated of
        CasValid cas -> Right cas
        CasInvalid raw defect -> Left (casDefectText raw defect)
        CasAbsent -> Left "a CAS number is missing"

{- | An input or a waste selector names a provider, or a flow and perhaps a
location; a biosphere selector names a flow. Sending both a provider and a
flow, or a key the kind does not take, is refused rather than resolved by
precedence: a caller who meant a flow and typed a provider would otherwise
edit whatever the provider happened to name.
-}
toSelector :: ExchangeSelectorAPI -> Either [Text] ExchangeSelector
toSelector es = case (T.toLower (T.strip (esKind es)), esProvider es, esFlow es, esLocation es) of
    ("input", Just provider, Nothing, Nothing) -> Right (SelectInput provider)
    ("waste", Just provider, Nothing, Nothing) -> Right (SelectWaste provider)
    ("input", Nothing, Just flowId, location) -> (`SelectUnlinkedInput` fmap readExchangeLocation location) <$> flowNamed flowId
    ("waste", Nothing, Just flowId, location) -> (`SelectUnlinkedWaste` fmap readExchangeLocation location) <$> flowNamed flowId
    ("biosphere", Nothing, Just flowId, Nothing) -> SelectBiosphere <$> flowNamed flowId
    (kind, _, _, _)
        | kind `elem` ["input", "waste"] ->
            Left ["a selector of kind " <> kind <> " names its supplier, or its flow and perhaps its location, and nothing else"]
        | kind == "biosphere" ->
            Left ["a selector of kind biosphere names its flow, and nothing else"]
        | otherwise ->
            Left ["unknown selector kind: " <> kind <> " (expected input|waste|biosphere)"]
  where
    flowNamed :: Text -> Either [Text] UUID
    flowNamed flowId = maybe (Left ["not a flow identifier: " <> flowId]) Right (UUID.fromText flowId)

-- | A selector as the wire writes it, which 'toSelector' reads back.
selectorAPI :: ExchangeSelector -> ExchangeSelectorAPI
selectorAPI = \case
    SelectInput provider -> ExchangeSelectorAPI "input" (Just provider) Nothing Nothing
    SelectWaste provider -> ExchangeSelectorAPI "waste" (Just provider) Nothing Nothing
    SelectBiosphere flowId -> ExchangeSelectorAPI "biosphere" Nothing (Just (UUID.toText flowId)) Nothing
    SelectUnlinkedInput flowId location -> ExchangeSelectorAPI "input" Nothing (Just (UUID.toText flowId)) (locationCode <$> location)
    SelectUnlinkedWaste flowId location -> ExchangeSelectorAPI "waste" Nothing (Just (UUID.toText flowId)) (locationCode <$> location)

{- | A biosphere line names a flow by identifier, or in words. Both at once is
ambiguous and neither says nothing, so both are refused instead of picking a
winner.
-}
bioFlowRef :: BioExchangeAPI -> Either Text FlowRef
bioFlowRef be = case (beFlow be, beName be) of
    (Just _, Just _) -> Left "an emission or resource names its flow by identifier or in words, not both"
    (Nothing, Nothing) -> Left "an emission or resource needs either a flow identifier or a name, a compartment and a unit"
    (Just flowId, Nothing) ->
        maybe (Left (notAnIdentifier flowId)) (Right . FlowById) (UUID.fromText flowId)
    (Nothing, Just name) -> case (beCompartment be, beUnit be) of
        (Nothing, _) -> Left ("flow \"" <> name <> "\" needs a compartment (air, water, soil, natural resource)")
        -- The unit is half of what makes a flow named in words that flow, both
        -- when the words reach one the database declares and when they mint a
        -- new one (see 'Database.Author.authoredBioFlowUUID'), so it cannot be
        -- defaulted.
        (_, Nothing) -> Left ("flow \"" <> name <> "\" needs a unit")
        (Just medium, Just unit) -> do
            compartment <- compartmentStated medium (beSubCompartment be)
            Right (FlowByName name compartment unit)

-- | The compartment a request writes as a medium and perhaps a sub-compartment.
compartmentStated :: Text -> Maybe Text -> Either Text Compartment
compartmentStated medium sub = do
    reading <- first (T.pack . unknownMedium) (parseMedium medium)
    Right Compartment{compartmentName = reading, compartmentSub = sub}

{- | A name written into the identifier field is the common mistake, so the
refusal says where identifiers come from and how a name is written instead.
-}
notAnIdentifier :: Text -> Text
notAnIdentifier flowId =
    "not a flow identifier: "
        <> flowId
        <> " (an identifier is the UUID a flow search returns; a flow written in words is stated as its name, compartment and unit instead)"

bioDirection :: Text -> Either Text BioDirection
bioDirection raw = case T.toLower (T.strip raw) of
    "resource" -> Right Resource
    "emission" -> Right Emission
    other -> Left ("unknown direction: " <> other <> " (expected resource|emission)")
