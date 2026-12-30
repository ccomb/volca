{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Database.RecipeWrite
Description : What writing a process model into a database would do (pure)

A person names the suppliers and the flows of a model in words, or by an
identifier read somewhere. This module finds each one in the database that holds
the model and in those it buys from, writes in the files what it found, and says
what it did not find with what comes nearest. Nothing is guessed: two answers are
no answer.
-}
module Database.RecipeWrite (
    WriteContext (..),
    Background (..),
    Filled (..),
    Changed (..),
    fillBook,
) where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (find, transpose)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V

import Data.Indexing (groupInOrder)
import Data.Validation (Validation, andThen, failure, refusing, toEither)
import Database.Author
import Database.Block (askedFor, heldRows, listed, listedWith, productKey)
import Database.CrossLinking (IndexedDatabase (..), RowStanding (..), holdersOf, standings)
import Database.Line (sameUnit)
import Database.Rebuild (AdoptedFlows (..), identityWords)
import Database.Recipe (Blocking (..), described)
import Database.RecipeFile
import qualified Search.BM25 as BM25
import Search.Fuzzy (expandTokensGrouped)
import Search.Normalize (tokenize)
import SubstanceRegistry (CASNumber, Cas (..), casDefectText, casText, readCas, validCas)
import Types
import UnitConversion (UnitConfig)

-- | What a model can be written against: the database that holds it, those it buys from, and the units.
data WriteContext = WriteContext
    { wcDatabase :: !Database
    , wcBackgrounds :: ![Background]
    , wcUnits :: !UnitConfig
    }

-- | A loaded database that the one holding the model buys from, with the index that links its lines.
data Background = Background
    { bgIndex :: !IndexedDatabase
    , bgDatabase :: !Database
    }

-- | A model whose suppliers and flows were looked for, what was found written in its files.
data Filled = Filled
    { fiBook :: !RecipeBook
    , fiFlows :: !AdoptedFlows
    -- ^ What its suppliers and its flows bring, of what the database does not hold yet.
    , fiMissingSuppliers :: !(Map SupplierKey Blocking)
    , fiMissingFlows :: !(Map FlowKey Blocking)
    , fiLost :: ![SupplierKey]
    , fiElsewhere :: !(Map SupplierKey DatabaseName)
    , fiSeveral :: !(Map SupplierKey (NonEmpty DatabaseName))
    , fiChanged :: ![Changed]
    , fiWarnings :: ![Text]
    }

-- | A row that does not name what it named in the model kept, whether a person or the engine changed it.
data Changed = Changed
    { chKey :: !(Either SupplierKey FlowKey)
    , chBefore, chAfter :: !(Maybe Text)
    , chDatabase :: !(Maybe DatabaseName)
    -- ^ The one its supplier is now bought from, unless it is the one that holds the model.
    }
    deriving (Eq, Show)

-- | What a row becomes, or everything that refuses the write.
type Checked = Validation (NonEmpty Text)

-- | A row once looked for: what the file says from now on, how it stands or why it leads nowhere, and what it brings.
data Settled row standing = Settled
    { seRow :: !row
    , seStanding :: !(Either Blocking standing)
    , seFlows :: !AdoptedFlows
    , seWarnings :: ![Text]
    }

{- | The model sent, each supplier and each flow looked for. A row the kept model
already has is not refused for what happened to its supplier since: that is only
said.
-}
fillBook ::
    WriteContext ->
    -- | The model the database holds
    Recipes ->
    -- | The model sent
    RecipeBook ->
    Either (NonEmpty Text) Filled
fillBook given kept sent = do
    (suppliers, flows) <- toEither ((,) <$> M.traverseWithKey supplier (shSuppliers sheets) <*> M.traverseWithKey flow (shFlows sheets))
    book <- withRows (M.map seRow suppliers) (M.map seRow flows) sent
    let standing = M.mapMaybe (either (const Nothing) Just . seStanding) suppliers
    pure
        Filled
            { fiBook = book
            , fiFlows = withTheirUnits market (foldMap seFlows suppliers <> foldMap seFlows flows)
            , fiMissingSuppliers = M.mapMaybe missing suppliers
            , fiMissingFlows = M.mapMaybe missing flows
            , fiLost = [key | (key, Lost) <- M.toAscList standing]
            , fiElsewhere = M.fromDistinctAscList [(key, name) | (key, StandsElsewhere name) <- M.toAscList standing]
            , fiSeveral = M.fromDistinctAscList [(key, names) | (key, InSeveral names) <- M.toAscList standing]
            , fiChanged = changedRows (bookSheets (rsBook kept)) (bookSheets book)
            , fiWarnings = foldMap seWarnings suppliers <> foldMap seWarnings flows
            }
  where
    sheets, before :: Sheets
    sheets = bookSheets sent
    before = bookSheets (rsBook kept)

    market :: Market
    market = marketOf given kept sent

    supplier :: SupplierKey -> SupplierRow -> Checked (Settled SupplierRow RowStanding)
    supplier key row = settleSupplier market (Asking key (sinceKept identifierOf (M.lookup key (shSuppliers before)) row) (M.findWithDefault mempty key taken)) row

    taken :: Map SupplierKey (Set Taken)
    taken = suppliersTaken sheets

    flow :: FlowKey -> FlowRow -> Checked (Settled FlowRow ())
    flow key row = settleFlow (mkContext market) (sinceKept flId (M.lookup key (shFlows before)) row) key row

    missing :: Settled row standing -> Maybe Blocking
    missing = either Just (const Nothing) . seStanding

-- | Whether the person who writes says something of a row, or only sends back one whose identifier the engine recorded.
data Said = Afresh | AsKept
    deriving (Eq)

sinceKept :: (Eq row) => (row -> Maybe found) -> Maybe row -> row -> Said
sinceKept recorded kept row = if isJust (recorded row) && kept == Just row then AsKept else Afresh

identifierOf :: SupplierRow -> Maybe SupplierId
identifierOf (Ordinary _ found) = found
identifierOf (Made _) = Nothing

changedRows :: Sheets -> Sheets -> [Changed]
changedRows before after =
    [ Changed{chKey = Left key, chBefore = refText <$> old, chAfter = refText <$> new, chDatabase = homeName . siHome =<< new}
    | (key, row) <- M.toAscList (shSuppliers after)
    , let new = identifierOf row
          old = identifierOf =<< M.lookup key (shSuppliers before)
    , new /= old
    ]
        <> [ Changed{chKey = Right key, chBefore = UUID.toText <$> old, chAfter = UUID.toText <$> flId row, chDatabase = Nothing}
           | (key, row) <- M.toAscList (shFlows after)
           , let old = flId =<< M.lookup key (shFlows before)
           , flId row /= old
           ]
  where
    refText :: SupplierId -> Text
    refText = processRefText . refOf

    homeName :: SupplierHome -> Maybe DatabaseName
    homeName Here = Nothing
    homeName (In name) = Just name

refOf :: SupplierId -> ProcessRef
refOf found = ProcessRef (siActivity found) (siProduct found)

-- ---------------------------------------------------------------------------
-- Where the suppliers are looked for
-- ---------------------------------------------------------------------------

-- | Everything a row of @suppliers.csv@ can name, gathered once for all the rows of a write.
data Market = Market
    { mkContext :: !AuthorContext
    , mkUnitsHeld :: !UnitDB
    -- ^ The units the database has before the write.
    , mkOwn :: !Seller
    , mkBackgrounds :: !(Map DatabaseName Seller)
    , mkIndexes :: ![IndexedDatabase]
    , mkBought :: ![DatabaseName]
    -- ^ The databases it buys from, loaded or not.
    , mkVariants :: ![Offer]
    -- ^ What the model sent makes, by the identifiers its texts give.
    , mkStandings :: !(Map SupplierKey RowStanding)
    }

{- | A database whose processes a row can name. What finds them in words is left
lazy: most writes ask neither index of a large database.
-}
data Seller = Seller
    { slHome :: !SupplierHome
    , slDatabase :: !Database
    , slSells :: !(ProcessRef -> Bool)
    , slByWords :: Map Sought (NonEmpty ProcessRef)
    , slSearch :: BM25.BM25Index
    }

-- | What finds a process in words. Each text is compared as it is written.
data Sought = Sought
    { soProcess, soPlace, soProduct :: !Text
    }
    deriving (Eq, Ord)

-- | A process a row can name, in the words of the database that holds it.
data Offer = Offer
    { ofRef :: !ProcessRef
    , ofWords :: !SupplierWords
    , ofFrom :: !(Either Variant Supplier)
    -- ^ The variant of this model that makes it, or the process already there.
    }

marketOf :: WriteContext -> Recipes -> RecipeBook -> Market
marketOf given kept sent =
    Market
        { mkContext = context
        , mkUnitsHeld = dbUnits db
        , mkOwn = sellerOf Here (\ref -> productKey ref `M.member` written) db
        , mkBackgrounds = M.fromList [(nameOf one, sellerOf (In (nameOf one)) (const True) (bgDatabase one)) | one <- wcBackgrounds given]
        , mkIndexes = indexes
        , mkBought = map DatabaseName (dbDependsOn db) <> map nameOf (wcBackgrounds given)
        , mkVariants = variantsOffered context kept sent
        , mkStandings = standings indexes written kept{rsBook = sent}
        }
  where
    db :: Database
    db = wcDatabase given

    context :: AuthorContext
    context = contextOf given sent

    indexes :: [IndexedDatabase]
    indexes = map bgIndex (wcBackgrounds given)

    nameOf :: Background -> DatabaseName
    nameOf = DatabaseName . idbName . bgIndex

    -- What the kept model makes goes with it: only what the sent one makes can be bought.
    written :: ActivityMap
    written = M.withoutKeys (heldRows db) (S.fromList (map (productKey . snd) (madeVariants kept)))

{- | What the model is written in: the units of the database, those of the ones it
buys from, and those its recipes and its flows state.
-}
contextOf :: WriteContext -> RecipeBook -> AuthorContext
contextOf given sent = withStatedUnits stated (editingContext (wcUnits given) (wcDatabase given) (map bgDatabase (wcBackgrounds given)))
  where
    stated :: [Text]
    stated = map (rpUnit . rcProduct) (M.elems (shRecipes (bookSheets sent))) <> map flUnit (M.elems (shFlows (bookSheets sent)))

variantsOffered :: AuthorContext -> Recipes -> RecipeBook -> [Offer]
variantsOffered context kept sent =
    [ Offer{ofRef = identityOf context named recorded, ofWords = said, ofFrom = Left variant}
    | (variant, Right texts) <- M.toAscList (described sent)
    , Just named <- [identityWords context texts]
    , let said = SupplierWords{swProcess = iwProcess named, swPlace = iwPlace named, swProduct = iwProduct named, swUnit = iwUnit named, swDatabase = Here}
    ]
  where
    recorded :: Maybe (NonEmpty ProcessRef)
    recorded = NE.nonEmpty (map snd (madeVariants kept))

sellerOf :: SupplierHome -> (ProcessRef -> Bool) -> Database -> Seller
sellerOf home sells db =
    Seller
        { slHome = home
        , slDatabase = db
        , slSells = sells
        , slByWords = groupInOrder [(soughtIn (ofWords offer), ref) | key <- V.toList (dbProcessIdTable db), let ref = uncurry ProcessRef key, sells ref, Just offer <- [offerAt home db ref]]
        , slSearch = fromMaybe (BM25.indexActivities (dbActivities db) (dbTechFlows db)) (dbBM25Index db)
        }

soughtIn :: SupplierWords -> Sought
soughtIn said = Sought{soProcess = swProcess said, soPlace = swPlace said, soProduct = swProduct said}

-- | A process of a database under this identifier, its unit the one its product is counted in.
offerAt :: SupplierHome -> Database -> ProcessRef -> Maybe Offer
offerAt home db ref = do
    pid <- M.lookup (productKey ref) (dbProcessIdLookup db)
    activity <- dbActivities db V.!? fromIntegral pid
    supplier <- supplying pid
    (name, unit) <- productOf
    pure Offer{ofRef = ref, ofWords = SupplierWords{swProcess = T.strip (activityName activity), swPlace = T.strip (activityLocation activity), swProduct = T.strip name, swUnit = unit, swDatabase = home}, ofFrom = Right supplier}
  where
    supplying :: ProcessId -> Maybe Supplier
    supplying = case home of
        Here -> supplierHere db
        In _ -> supplierElsewhere db

    productOf :: Maybe (Text, Text)
    productOf = asProduct <|> asWaste

    asProduct, asWaste :: Maybe (Text, Text)
    asProduct = (\flow -> (tfName flow, unitOf (tfUnitId flow))) <$> M.lookup (prProduct ref) (dbTechFlows db)
    asWaste = (\flow -> (wfName flow, unitOf (wfUnitId flow))) <$> M.lookup (prProduct ref) (dbWasteFlows db)

    unitOf :: UUID -> Text
    unitOf unit = foldMap unitName (M.lookup unit (dbUnits db))

-- | The offers a database makes under these words.
offersIn :: Seller -> Sought -> [Offer]
offersIn seller sought = mapMaybe (offerAt (slHome seller) (slDatabase seller)) (foldMap toList (M.lookup sought (slByWords seller)))

-- ---------------------------------------------------------------------------
-- A supplier
-- ---------------------------------------------------------------------------

-- | The row that asks, whether it says something new, and what the lines do with its supplier.
data Asking = Asking
    { asKey :: !SupplierKey
    , asSaid :: !Said
    , asTaken :: !(Set Taken)
    }

settleSupplier :: Market -> Asking -> SupplierRow -> Checked (Settled SupplierRow RowStanding)
settleSupplier market asking row = case row of
    Made _ -> pure (untouched row (Right Stands))
    Ordinary said found
        | In name <- swDatabase said, name `notElem` mkBought market, asSaid asking == Afresh -> refuse ("this database does not buy from " <> databaseText name)
        | otherwise -> case answered market asking said found of
            Nowhere standing -> pure (untouched row standing)
            Offered standing offer -> suppliedBy market asking said standing offer
  where
    refuse :: Text -> Checked a
    refuse = failure . supplierPlace (asKey asking)

untouched :: row -> Either Blocking standing -> Settled row standing
untouched row standing = Settled{seRow = row, seStanding = standing, seFlows = mempty, seWarnings = []}

supplierPlace :: SupplierKey -> Text -> Text
supplierPlace (SupplierKey key) = (("suppliers.csv, " <> key <> ": ") <>)

databaseText :: DatabaseName -> Text
databaseText (DatabaseName name) = name

-- | What the databases answer to a row.
data Answered
    = Nowhere !(Either Blocking RowStanding)
    | Offered !RowStanding !Offer

answered :: Market -> Asking -> SupplierWords -> Maybe SupplierId -> Answered
answered market asking said found = case refOf <$> found of
    Nothing -> byWords
    Just ref -> case swDatabase said of
        Here -> here ref
        In name -> there name ref
  where
    lacking :: Text -> Answered
    lacking = Nowhere . Left . Blocking . supplierPlace (asKey asking)

    -- A row the engine kept says what it named, though nothing answers it any more.
    unlessKept :: RowStanding -> Answered -> Answered
    unlessKept standing fresh = if asSaid asking == AsKept then Nowhere (Right standing) else fresh

    sellers :: [Seller]
    sellers = case swDatabase said of
        Here -> mkOwn market : M.elems (mkBackgrounds market)
        In name -> toList (M.lookup name (mkBackgrounds market))

    byWords :: Answered
    byWords = case (swDatabase said, sellers) of
        (In name, []) -> lacking (databaseText name <> " is not loaded")
        (home, _) -> case [one | home == Here, one <- mkVariants market, soughtIn (ofWords one) == sought] <> concatMap (`offersIn` sought) sellers of
            [] -> lacking ("no process" <> ofHome home <> " has this name, this place and this product" <> nearest sellers said)
            [only] -> Offered Stands only
            several -> lacking ("several processes have this name, this place and this product: write in id the one that is meant, " <> listedWith "or" [processRefText (ofRef one) <> " (" <> whereabouts one <> ")" | one <- several])

    sought :: Sought
    sought = soughtIn said

    ofHome :: SupplierHome -> Text
    ofHome = \case
        Here -> ""
        In name -> " of " <> databaseText name

    here :: ProcessRef -> Answered
    here ref
        | Just made <- find ((== ref) . ofRef) (mkVariants market) = Offered Stands made
        | slSells (mkOwn market) ref, Just own <- offerAt Here (slDatabase (mkOwn market)) ref = Offered Stands own
        | otherwise = unlessKept Lost $ case M.keys (holdersOf (mkIndexes market) ref) of
            [] -> unknown ref
            [name] -> at (DatabaseName name) Stands ref
            several -> lacking (listed several <> " hold this process: write in database the one that is meant")

    there :: DatabaseName -> ProcessRef -> Answered
    there name ref = case M.lookup (asKey asking) (mkStandings market) of
        Just Stands -> at name Stands ref
        Just (StandsElsewhere other) -> at other (StandsElsewhere other) ref
        Just (InSeveral names) -> unlessKept (InSeveral names) (lacking (listed (map databaseText (toList names)) <> " hold this process, and " <> databaseText name <> " does not: write in database the one that is meant"))
        Just Lost -> unlessKept Lost (absent name ref)
        Nothing -> unlessKept Lost (absent name ref)

    at :: DatabaseName -> RowStanding -> ProcessRef -> Answered
    at name standing ref = maybe (unlessKept Lost (unknown ref)) (Offered standing) $ do
        seller <- M.lookup name (mkBackgrounds market)
        offerAt (slHome seller) (slDatabase seller) ref

    absent :: DatabaseName -> ProcessRef -> Answered
    absent name ref
        | name `M.member` mkBackgrounds market = unknown ref
        | otherwise = lacking (databaseText name <> " is not loaded")

    unknown :: ProcessRef -> Answered
    unknown ref = lacking ("no process has the identifier " <> processRefText ref <> nearest sellers said)

whereabouts :: Offer -> Text
whereabouts offer = case (ofFrom offer, swDatabase (ofWords offer)) of
    (Left variant, _) -> "made by " <> askedFor variant
    (Right _, Here) -> "in this database"
    (Right _, In name) -> "in " <> databaseText name

{- | The first processes the search gives for a name and a product, each database
in turn when there are several.
-}
nearest :: [Seller] -> SupplierWords -> Text
nearest sellers said = case take 5 (concat (transpose (map (take 5 . searched) sellers))) of
    [] -> ""
    found -> "; nearest: " <> T.intercalate "; " found
  where
    searched :: Seller -> [Text]
    searched seller =
        [ swProcess (ofWords one) <> " (" <> swPlace (ofWords one) <> ")" <> from seller <> ", which makes " <> swProduct (ofWords one)
        | (document, _) <- BM25.ranked index (zip typed (expandTokensGrouped index typed))
        , Just ref <- [uncurry ProcessRef <$> dbProcessIdTable (slDatabase seller) V.!? document]
        , slSells seller ref
        , Just one <- [offerAt (slHome seller) (slDatabase seller) ref]
        ]
      where
        index :: BM25.BM25Index
        index = slSearch seller

    typed :: [Text]
    typed = nubOrd (tokenize (swProcess said <> " " <> swProduct said))

    from :: Seller -> Text
    from seller = case (sellers, slHome seller) of
        ([_], _) -> ""
        (_, Here) -> " of this database"
        (_, In name) -> " of " <> databaseText name

-- | A row whose supplier was found: the words it lacks filled in, those it has compared.
suppliedBy :: Market -> Asking -> SupplierWords -> RowStanding -> Offer -> Checked (Settled SupplierRow RowStanding)
suppliedBy market asking said standing offer = case asSaid asking of
    Afresh -> refusing contrary (settled [])
    AsKept -> pure (settled contrary)
  where
    settled :: [Text] -> Settled SupplierRow RowStanding
    settled told = case ofFrom offer of
        Left variant ->
            (untouched (Made variant) (Right standing)){seWarnings = [place ("this model makes this process, so the row now names " <> askedFor variant)]}
        Right supplier ->
            let row = Ordinary words' (Just SupplierId{siHome = swDatabase words', siActivity = prActivity (ofRef offer), siProduct = prProduct (ofRef offer)})
             in case brought supplier of
                    Left why -> (untouched row (Left (Blocking (place why)))){seWarnings = told}
                    Right flows -> Settled{seRow = row, seStanding = Right standing, seFlows = flows, seWarnings = told}

    place :: Text -> Text
    place = supplierPlace (asKey asking)

    offered :: SupplierWords
    offered = ofWords offer

    -- A row that stands elsewhere keeps naming the database it was recorded in: it is for a person to move it.
    words' :: SupplierWords
    words' =
        SupplierWords
            { swProcess = orElse swProcess
            , swPlace = orElse swPlace
            , swProduct = orElse swProduct
            , swUnit = orElse swUnit
            , swDatabase = if swDatabase said == Here then swDatabase offered else swDatabase said
            }

    orElse :: (SupplierWords -> Text) -> Text
    orElse word = if T.null (word said) then word offered else word said

    contrary :: [Text]
    contrary =
        map place $
            [ "process is " <> swProcess said <> ", and this process is " <> swProcess offered | differs swProcess (==)
            ]
                <> ["place is " <> swPlace said <> ", and this process is in " <> swPlace offered | differs swPlace (==)]
                <> ["product is " <> swProduct said <> ", and this process makes " <> swProduct offered | differs swProduct (==)]
                <> ["unit is " <> swUnit said <> ", and this process is counted in " <> swUnit offered | differs swUnit (sameUnit (acUnitConfig (mkContext market)))]

    differs :: (SupplierWords -> Text) -> (Text -> Text -> Bool) -> Bool
    differs word same = not (T.null (word said)) && not (word said `same` word offered)

    -- A treatment converts nothing: an amount in another unit than its own would count as if it were in it.
    brought :: Supplier -> Either Text AdoptedFlows
    brought supplier = case supUnit supplier of
        TreatedIn unit
            | not (sameUnit (acUnitConfig (mkContext market)) unit (swUnit offered)) ->
                Left ("this supplier is counted in \"" <> unit <> "\", and what it treats in \"" <> swUnit offered <> "\": an amount handed to it cannot be converted")
        _ -> do
            products <- if AsInput `S.member` asTaken asking then adoptTechFlow (mkContext market) supplier else Right Nothing
            wastes <- if AsWaste `S.member` asTaken asking then adoptWasteFlow (mkContext market) supplier else Right Nothing
            pure mempty{afTech = toList products, afWaste = toList wastes}

-- | Each flow once, with the units the database has no row for.
withTheirUnits :: Market -> AdoptedFlows -> AdoptedFlows
withTheirUnits market flows = AdoptedFlows{afTech = tech, afWaste = waste, afBio = bio, afUnits = M.elems (M.restrictKeys (M.withoutKeys units (M.keysSet (mkUnitsHeld market))) needed)}
  where
    tech = once tfId (afTech flows)
    waste = once wfId (afWaste flows)
    bio = once bfId (afBio flows)

    units :: UnitDB
    units = dbUnits (acDb (mkContext market))

    needed :: Set UUID
    needed = S.fromList (map tfUnitId tech <> map wfUnitId waste <> map bfUnitId bio)

    once :: (flow -> UUID) -> [flow] -> [flow]
    once key = M.elems . M.map NE.head . groupInOrder . map (\flow -> (key flow, flow))

-- ---------------------------------------------------------------------------
-- A flow
-- ---------------------------------------------------------------------------

settleFlow :: AuthorContext -> Said -> FlowKey -> FlowRow -> Checked (Settled FlowRow ())
settleFlow context since (FlowKey key) row = ((,) <$> medium <*> number) `andThen` uncurry looked
  where
    place :: Text -> Text
    place = (("flows.csv, " <> key <> ": ") <>)

    lacking :: Text -> Checked (Settled FlowRow ())
    lacking = pure . untouched row . Left . Blocking . place

    medium :: Checked (Maybe Medium)
    medium
        | T.null (flCompartment row) = pure Nothing
        | otherwise = either (failure . place . T.pack . unknownMedium) (pure . Just) (parseMedium (flCompartment row))

    number :: Checked (Maybe CASNumber)
    number = case readCas (flCas row) of
        CasAbsent -> pure Nothing
        CasValid cas -> pure (Just cas)
        CasInvalid raw defect -> failure (place (casDefectText raw defect))

    looked :: Maybe Medium -> Maybe CASNumber -> Checked (Settled FlowRow ())
    looked stated cas = case (flId row, stated) of
        (Just flow, _) -> maybe (lacking ("no flow has the identifier " <> UUID.toText flow)) (held stated cas) (findBioFlow context flow)
        (Nothing, _) | T.null (flName row) -> lacking "name is empty"
        (Nothing, Nothing) -> lacking "compartment is empty"
        (Nothing, Just within) ->
            let compartment = Compartment{compartmentName = within, compartmentSub = if T.null (flSubcompartment row) then Nothing else Just (flSubcompartment row)}
             in case findBioFlowsByName context (flName row) compartment of
                    [] -> created compartment cas
                    [only] -> held stated cas only
                    several -> case filter inItsUnit several of
                        [only] -> held stated cas only
                        [] -> lacking (severalFound several)
                        alike -> lacking (severalFound alike)

    inItsUnit :: FoundBioFlow -> Bool
    inItsUnit found = T.null (flUnit row) || sameUnit (acUnitConfig context) (flUnit row) (fbUnit found)

    severalFound :: [FoundBioFlow] -> Text
    severalFound several = "several flows have this name and this compartment: write in id the one that is meant, " <> listedWith "or" [UUID.toText (bfId (fbFlow one)) <> " (" <> fbUnit one <> ")" | one <- several]

    created :: Compartment -> Maybe CASNumber -> Checked (Settled FlowRow ())
    created compartment cas = case flNew row of
        Nothing -> lacking "no such flow is known: give in new the reason to create it"
        Just why
            | T.null (flUnit row) -> lacking "unit is empty"
            | otherwise -> case flowNamed context NewFlow{nfName = flName row, nfCompartment = compartment, nfUnit = flUnit row, nfCas = cas} of
                Left refusal -> failure (place refusal)
                Right (Held found) -> held (Just (compartmentName compartment)) cas found
                Right (Introduced flow) ->
                    pure
                        Settled
                            { seRow = row{flId = Just (bfId flow)}
                            , seStanding = Right ()
                            , seFlows = mempty{afBio = [flow]}
                            , seWarnings = [place ("this flow is created, and may count in no score: " <> cellReasonText why)]
                            }

    held :: Maybe Medium -> Maybe CASNumber -> FoundBioFlow -> Checked (Settled FlowRow ())
    held stated cas found = case (since, unitOfHeld context found) of
        (_, Left refusal) -> lacking refusal
        (Afresh, Right unit) -> refusing contrary (settled unit [])
        (AsKept, Right unit) -> pure (settled unit contrary)
      where
        flow :: BiosphereFlow
        flow = fbFlow found

        settled :: UUID -> [Text] -> Settled FlowRow ()
        settled unit told =
            Settled
                { seRow = filledRow
                , seStanding = Right ()
                , seFlows = case fbHome found of
                    InEditedDatabase -> mempty
                    InDependency -> mempty{afBio = [flow{bfUnitId = unit}]}
                , seWarnings = told <> [place "this flow exists, and is not created" | since == Afresh, not (isAuthoredBioFlow (dbUnits (acDb context)) flow), Just _ <- [flNew row]]
                }

        filledRow :: FlowRow
        filledRow =
            row
                { flName = orElse (flName row) (bfName flow)
                , flCompartment = orElse (flCompartment row) (foldMap (mediumText . compartmentName) (bfCompartment flow))
                , flSubcompartment = orElse (flSubcompartment row) subcompartment
                , flUnit = orElse (flUnit row) (fbUnit found)
                , flId = Just (bfId flow)
                }

        orElse :: Text -> Text -> Text
        orElse said known = if T.null said then known else said

        subcompartment :: Text
        subcompartment = fromMaybe "" (compartmentSub =<< bfCompartment flow)

        contrary :: [Text]
        contrary =
            map place $
                ["name is " <> flName row <> ", and this flow is " <> bfName flow | differs (flName row) (bfName flow)]
                    <> ["compartment is " <> flCompartment row <> ", and this flow is in " <> mediumText within | Just asked <- [stated], Just within <- [compartmentName <$> bfCompartment flow], asked /= within]
                    <> ["subcompartment is " <> flSubcompartment row <> ", and this flow is in " <> subcompartment | differs (flSubcompartment row) subcompartment]
                    <> ["unit is " <> flUnit row <> ", and this flow is counted in " <> fbUnit found | not (inItsUnit found)]
                    <> ["cas is " <> casText asked <> ", and this flow has " <> casText known | Just asked <- [cas], Just known <- [validCas (bfCAS flow)], asked /= known]

        differs :: Text -> Text -> Bool
        differs said known = not (T.null said) && foldName said /= foldName known
