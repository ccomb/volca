{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Round-trip contract for the EcoSpold1 writer (the inverse of
"EcoSpold.Parser1"). Three properties:

  (a) idempotence modulo volatile metadata: write, parse, write again,
      and the two serialisations are byte-identical when the volatile
      @generator@ attribute is omitted ('canonicalWriterOptions');
  (b) semantic round-trip: parse(write(D)) reproduces the observable
      structure of D (names, amounts, units, roles/directions, compartments,
      CAS, comments), compared order-insensitively;
  (c) score-equivalence: a sample activity yields the same direct LCIA
      inventory (biosphere flow amounts, keyed by flow name) after a
      write→parse→build round-trip, within tolerance.
-}
module EcoSpold1WriterSpec (spec) where

import Control.Exception (IOException, try)
import Control.Monad (forM_)
import qualified Data.ByteString.Char8 as BC
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isLeft, isRight)
import Data.List (sort)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (Day, fromGregorian)
import qualified Data.UUID as UUID
import SubstanceRegistry (Cas (..), readCas, statedCas)
import System.Directory (makeAbsolute)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (proc, readCreateProcessWithExitCode)
import Test.Hspec

import qualified Database as DB
import Database.ExportNote (ExportNote (..), NoteLevel (..), noteLines)
import Database.Loader (defaultLoadOptions, loadDatabaseWithLocationAliases)
import EcoSpold.Common (ParsedDataset (..), escapeXmlAttr, formatDouble)
import EcoSpold.Parser1 (parseAllWithXeno)
import EcoSpold.Writer1
import qualified Matrix
import PackedLines (pack)
import TestHelpers (documentedBy, everySection, lostFrom, spreadEveryLine, statedSpreads)
import Types
import UnitConversion (defaultUnitConfig)

-- ---------------------------------------------------------------------------
-- Fixture: a small in-memory database, distilled from EcoSpold1Spec's minimalXml
-- (one production activity: 1 kWh electricity, with a fossil-CO2 emission and
--  a natural-gas resource input). Built straight from the parser output so the
-- flow/unit UUIDs already line up with the EcoSpold1 UUID scheme.
-- ---------------------------------------------------------------------------

minimalXml :: BC.ByteString
minimalXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"42\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"electricity production\" category=\"Energy\""
        , "                           subCategory=\"Electricity\" unit=\"kWh\""
        , "                           generalComment=\"A comment\"/>"
        , "        <geography location=\"DE\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"electricity, high voltage\" category=\"Energy\""
        , "                subCategory=\"Electricity\" unit=\"kWh\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"2\" name=\"Carbon dioxide, fossil\" category=\"air\""
        , "                subCategory=\"low population density\" unit=\"kg\" meanValue=\"0.05\""
        , "                CASNumber=\"124-38-9\">"
        , "        <outputGroup>4</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"3\" name=\"natural gas\" category=\"resource\""
        , "                subCategory=\"in ground\" unit=\"MJ\" meanValue=\"10.0\">"
        , "        <inputGroup>4</inputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

{- | Three datasets that pin what a number means across an export.

One substance (@Carbon dioxide, fossil@, number 100) is emitted by all three,
at the second position in two of them and at the first in the third. Two
products carry the same name, category and unit and differ only by geography,
each numbered after its own dataset.

Numbering exchanges by their position instead would re-import this as two
carbon dioxide flows (positions 1 and 2) and fuse the two electricity products
into one (both at position 1).
-}
sharedFlowXml :: BC.ByteString
sharedFlowXml =
    BC.unlines
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
        , "  <dataset number=\"1\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"electricity, low voltage\" category=\"Energy\" unit=\"kWh\"/>"
        , "        <geography location=\"CH\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"1\" name=\"electricity, low voltage\" category=\"Energy\" unit=\"kWh\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"100\" name=\"Carbon dioxide, fossil\" category=\"air\" unit=\"kg\" meanValue=\"0.05\">"
        , "        <outputGroup>4</outputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "  <dataset number=\"2\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"electricity, low voltage\" category=\"Energy\" unit=\"kWh\"/>"
        , "        <geography location=\"DE\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"2\" name=\"electricity, low voltage\" category=\"Energy\" unit=\"kWh\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"100\" name=\"Carbon dioxide, fossil\" category=\"air\" unit=\"kg\" meanValue=\"0.42\">"
        , "        <outputGroup>4</outputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "  <dataset number=\"3\">"
        , "    <metaInformation>"
        , "      <processInformation>"
        , "        <referenceFunction name=\"heat, district network\" category=\"Energy\" unit=\"MJ\"/>"
        , "        <geography location=\"CH\" />"
        , "      </processInformation>"
        , "    </metaInformation>"
        , "    <flowData>"
        , "      <exchange number=\"100\" name=\"Carbon dioxide, fossil\" category=\"air\" unit=\"kg\" meanValue=\"0.07\">"
        , "        <outputGroup>4</outputGroup>"
        , "      </exchange>"
        , "      <exchange number=\"3\" name=\"heat, district network\" category=\"Energy\" unit=\"MJ\" meanValue=\"1.0\">"
        , "        <outputGroup>0</outputGroup>"
        , "      </exchange>"
        , "    </flowData>"
        , "  </dataset>"
        , "</ecoSpold>"
        ]

{- | Parsed fixture as a 'SimpleDatabase'. Fails the spec loudly if the
fixture can't be parsed (it is a known-good EcoSpold1 document).
-}
fixtureDb :: IO SimpleDatabase
fixtureDb = case parseAllWithXeno minimalXml of
    Left err -> fail ("fixture parse failed: " ++ err)
    Right results -> case sequence results of
        Left err -> fail ("fixture dataset failed: " ++ err)
        Right datasets -> pure (assembleSimpleDb datasets)

-- | Fold the per-dataset readings into a 'SimpleDatabase'.
assembleSimpleDb :: [ParsedDataset] -> SimpleDatabase
assembleSimpleDb datasets =
    SimpleDatabase
        { sdbActivities = M.fromList [(processKey a, a) | ParsedDataset{pdActivity = a} <- datasets]
        , sdbTechFlows = M.fromList [(tfId f, f) | ParsedDataset{pdTechFlows = tfs} <- datasets, f <- tfs]
        , sdbBioFlows = M.fromList [(bfId f, f) | ParsedDataset{pdBioFlows = bfs} <- datasets, f <- bfs]
        , sdbWasteFlows = M.fromList [(wfId f, f) | ParsedDataset{pdWasteFlows = wfs} <- datasets, f <- wfs]
        , sdbUnits = M.fromList [(unitId u, u) | ParsedDataset{pdUnits = us} <- datasets, u <- us]
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

{- | An injective @(activityUUID, productUUID)@ key for the matrix builder. The
writer round-trip depends only on flow ids, not on this key, so any injective
choice works: we reuse the reference product's flow id (falling back to the
first exchange's) for both slots.
-}
processKey :: Activity -> (UUID, UUID)
processKey act =
    case mapMaybe refId (exchanges act) of
        (fid : _) -> (fid, fid)
        [] -> case exchanges act of
            (e : _) -> (exchangeFlowId e, exchangeFlowId e)
            [] -> (UUID.nil, UUID.nil)
  where
    refId e = if exchangeIsReference e then Just (exchangeFlowId e) else Nothing

-- ---------------------------------------------------------------------------
-- Hand-built fixtures for boundary cases (empty DB, escaping/unicode, linked
-- supplier, Final-waste-flows, non-finite amount). Built straight from the
-- domain types so the writer's export-boundary checks can be exercised on data
-- the parser would never itself produce (a NaN amount, a dangling link).
-- ---------------------------------------------------------------------------

kgUnit :: UUID
kgUnit = read "11111111-0000-4000-8000-000000000001"

units1 :: UnitDB
units1 = M.singleton kgUnit (Unit kgUnit "kg" "kg" "")

{- | A single-activity database with one reference product and the given
extra exchanges, named @name@ so its flows resolve from @techs@/@bios@/@wastes@.
-}
soloDb :: Text -> UUID -> [Exchange] -> TechFlowDB -> BioFlowDB -> WasteFlowDB -> SimpleDatabase
soloDb name prodU extra techs bios wastes =
    SimpleDatabase
        { sdbActivities = M.singleton (prodU, prodU) act
        , sdbTechFlows = M.insert prodU (TechnosphereFlow prodU name kgUnit M.empty CasAbsent Nothing) techs
        , sdbBioFlows = bios
        , sdbWasteFlows = wastes
        , sdbUnits = units1
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }
  where
    ref = TechnosphereExchange prodU 1.0 kgUnit ReferenceProduct Nothing ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing
    act = Activity name [] [] M.empty M.empty "GLO" LocationDeclared "kg" (packExchanges (ref : extra)) M.empty Nothing Nothing Nothing noDates noEdition noQualityRating

-- | Empty database: no activities, no flows.
emptyDb :: SimpleDatabase
emptyDb = SimpleDatabase M.empty M.empty M.empty M.empty M.empty noDocumentation M.empty [] SignedReferences

{- | Two activities where the consumer's technosphere input is a resolved link
to the supplier. The link UUID is the supplier's stored activity UUID
('supplierLink', the first component of its 'sdbActivities' key), which
'checkEcoSpold1Exportable' / 'supplierNumberIndex' resolve to a dataset number.
Passing a UUID absent from the database instead models a dangling supplier link.
-}
linkedDb :: UUID -> SimpleDatabase
linkedDb link =
    SimpleDatabase
        { sdbActivities = M.fromList [((supU, supU), supplier), ((conU, conU), consumer)]
        , sdbTechFlows =
            M.fromList
                [ (supU, TechnosphereFlow supU "aaa supplier" kgUnit M.empty CasAbsent Nothing)
                , (conU, TechnosphereFlow conU "bbb consumer" kgUnit M.empty CasAbsent Nothing)
                ]
        , sdbBioFlows = M.empty
        , sdbWasteFlows = M.empty
        , sdbUnits = units1
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }
  where
    supU = supplierLink
    conU = read "33333333-0000-4000-8000-000000000001"
    mkAct nm prodU exs = Activity nm [] [] M.empty M.empty "GLO" LocationDeclared "kg" (packExchanges (refOf prodU : exs)) M.empty Nothing Nothing Nothing noDates noEdition noQualityRating
    refOf prodU = TechnosphereExchange prodU 1.0 kgUnit ReferenceProduct Nothing ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing
    supplier = mkAct "aaa supplier" supU []
    -- The consumer's input consumes the supplier's product and links to it.
    consumer = mkAct "bbb consumer" conU [TechnosphereExchange supU 2.0 kgUnit Input (Just link) ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing]

isBio :: Exchange -> Bool
isBio = \case
    BiosphereExchange{} -> True
    _ -> False

-- | 'linkedDb' whose supplier also buys a tenth of its own product, from itself.
selfBuyingDb :: SimpleDatabase
selfBuyingDb = db{sdbActivities = M.adjust buysItself (supplierLink, supplierLink) (sdbActivities db)}
  where
    db = linkedDb supplierLink
    buysItself a = a{activityLines = packExchanges (exchanges a ++ [TechnosphereExchange supplierLink 0.1 kgUnit Input (Just supplierLink) ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing])}

-- | Whether each input of a tenth, the one 'selfBuyingDb' adds, is bought from its own dataset's activity.
fromItself :: SimpleDatabase -> [Bool]
fromItself sdb =
    [ link == Just activity
    | ((activity, _), act) <- M.toList (sdbActivities sdb)
    , TechnosphereExchange{techRole = Input, techAmount = 0.1, techActivityLinkId = link} <- exchanges act
    ]

-- | 'linkedDb' with every activity dated so.
datedLinkedDb :: DatasetDates -> SimpleDatabase
datedLinkedDb dates = db{sdbActivities = M.map (\a -> a{activityDates = dates}) (sdbActivities db)}
  where
    db = linkedDb supplierLink

{- | 'linkedDb' with the consumer avoiding the supplier's product instead of
buying it, and that product named apart from the activity making it.
-}
avoidedDb :: SimpleDatabase
avoidedDb =
    db
        { sdbActivities = M.map (\a -> a{activityLines = packExchanges (map avoid (exchanges a))}) (sdbActivities db)
        , sdbTechFlows = M.adjust (\f -> f{tfName = "aaa product"}) supplierLink (sdbTechFlows db)
        }
  where
    db = linkedDb supplierLink
    avoid ex@TechnosphereExchange{techRole = Input} = ex{techRole = AvoidedProduct}
    avoid ex = ex

{- | A supplier written as two coproduct rows sharing one activity UUID, and a
consumer whose input names the first of them. Canonical order gives the two
supplier rows datasets 1 and 2, so a link resolved on the pair re-emits 1 while
a link resolved on the activity UUID alone re-emits whichever row the index kept.
-}
coproductDb :: SimpleDatabase
coproductDb =
    SimpleDatabase
        { sdbActivities =
            M.fromList
                [ ((supU, prodAU), mkAct "aaa supplier" prodAU [])
                , ((supU, prodBU), mkAct "aaa supplier" prodBU [])
                , ((conU, conU), mkAct "bbb consumer" conU [inputOnA])
                ]
        , sdbTechFlows =
            M.fromList
                [ (prodAU, TechnosphereFlow prodAU "aaa product a" kgUnit M.empty CasAbsent Nothing)
                , (prodBU, TechnosphereFlow prodBU "aaa product b" kgUnit M.empty CasAbsent Nothing)
                , (conU, TechnosphereFlow conU "bbb consumer" kgUnit M.empty CasAbsent Nothing)
                ]
        , sdbBioFlows = M.empty
        , sdbWasteFlows = M.empty
        , sdbUnits = units1
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }
  where
    supU = supplierLink
    prodAU = read "44444444-0000-4000-8000-00000000000a"
    prodBU = read "44444444-0000-4000-8000-00000000000b"
    conU = read "33333333-0000-4000-8000-000000000001"
    mkAct nm prodU exs = Activity nm [] [] M.empty M.empty "GLO" LocationDeclared "kg" (packExchanges (refOf prodU : exs)) M.empty Nothing Nothing Nothing noDates noEdition noQualityRating
    refOf prodU = TechnosphereExchange prodU 1.0 kgUnit ReferenceProduct Nothing ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing
    inputOnA = TechnosphereExchange prodAU 2.0 kgUnit Input (Just supU) ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing

{- | Two activities at one place, each making biogas beside a digestate of its
own, and two engines each buying the biogas of one of them, as two digestions
of different wastes do in a database read from EcoSpold 2.
-}
twinsDb :: SimpleDatabase
twinsDb =
    SimpleDatabase
        { sdbActivities =
            M.fromList
                [ ((digA, biogasU), mkAct "aaa digestion" biogasU [])
                , ((digA, digestateA), mkAct "aaa digestion" digestateA [])
                , ((digB, biogasU), mkAct "bbb digestion" biogasU [])
                , ((digB, digestateB), mkAct "bbb digestion" digestateB [])
                , ((engineC, engineC), mkAct "ccc engine" engineC [buying digA])
                , ((engineD, engineD), mkAct "ddd engine" engineD [buying digB])
                ]
        , sdbTechFlows =
            M.fromList
                [ (biogasU, TechnosphereFlow biogasU "biogas" kgUnit M.empty CasAbsent Nothing)
                , (digestateA, TechnosphereFlow digestateA "digestate a" kgUnit M.empty CasAbsent Nothing)
                , (digestateB, TechnosphereFlow digestateB "digestate b" kgUnit M.empty CasAbsent Nothing)
                , (engineC, TechnosphereFlow engineC "ccc engine" kgUnit M.empty CasAbsent Nothing)
                , (engineD, TechnosphereFlow engineD "ddd engine" kgUnit M.empty CasAbsent Nothing)
                ]
        , sdbBioFlows = M.empty
        , sdbWasteFlows = M.empty
        , sdbUnits = units1
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }
  where
    digA = read "66666666-0000-4000-8000-00000000000a"
    digB = read "66666666-0000-4000-8000-00000000000b"
    biogasU = read "77777777-0000-4000-8000-000000000001"
    digestateA = read "77777777-0000-4000-8000-00000000000a"
    digestateB = read "77777777-0000-4000-8000-00000000000b"
    engineC = read "88888888-0000-4000-8000-00000000000c"
    engineD = read "88888888-0000-4000-8000-00000000000d"
    mkAct nm prodU exs = Activity nm [] [] M.empty M.empty "GLO" LocationDeclared "kg" (packExchanges (refOf prodU : exs)) M.empty Nothing Nothing Nothing noDates noEdition noQualityRating
    refOf prodU = TechnosphereExchange prodU 1.0 kgUnit ReferenceProduct Nothing ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing
    buying supplier = TechnosphereExchange biogasU 2.0 kgUnit Input (Just supplier) ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing

{- | Tap water made by two datasets, in Italy and in the Netherlands, and a
consumer buying the Italian one through a link while stating no location, as an
input written through the engine's API does. The Dutch water is given as its
own product, as in a database read from EcoSpold 1, where each country's tap
water is a flow of its own, or as the same product as the Italian one.
-}
tapWaterDb :: UUID -> SimpleDatabase
tapWaterDb nlWaterU =
    SimpleDatabase
        { sdbActivities =
            M.fromList
                [ ((itU, waterU), mkAct "aaa tap water" "IT" waterU [])
                , ((nlU, nlWaterU), mkAct "aaa tap water" "NL" nlWaterU [])
                , ((conU, conU), mkAct "bbb consumer" "GLO" conU [input])
                ]
        , sdbTechFlows =
            M.fromList
                [ (waterU, TechnosphereFlow waterU "tap water" kgUnit M.empty CasAbsent Nothing)
                , (nlWaterU, TechnosphereFlow nlWaterU "tap water" kgUnit M.empty CasAbsent Nothing)
                , (conU, TechnosphereFlow conU "bbb consumer" kgUnit M.empty CasAbsent Nothing)
                ]
        , sdbBioFlows = M.empty
        , sdbWasteFlows = M.empty
        , sdbUnits = units1
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }
  where
    waterU = tapWaterU
    itU = read "66666666-0000-4000-8000-0000000000aa"
    nlU = read "66666666-0000-4000-8000-0000000000bb"
    conU = read "33333333-0000-4000-8000-000000000001"
    mkAct nm loc prodU exs = Activity nm [] [] M.empty M.empty loc LocationDeclared "kg" (packExchanges (refOf prodU : exs)) M.empty Nothing Nothing Nothing noDates noEdition noQualityRating
    refOf prodU = TechnosphereExchange prodU 1.0 kgUnit ReferenceProduct Nothing ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing
    input = TechnosphereExchange waterU 0.07 kgUnit Input (Just itU) ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing

tapWaterU :: UUID
tapWaterU = read "55555555-0000-4000-8000-000000000001"

-- | The day every export of this spec is made on, so its output does not move with the clock.
exportDay :: Day
exportDay = fromGregorian 2026 11 25

{- | The supplier's stored activity UUID, the first component of its
'sdbActivities' key, and the value a solver-resolved input carries in
'techActivityLinkId'. Deliberately a literal in a different namespace from
'generateActivityUUIDFromActivity' (mirroring a non-EcoSpold1-origin database),
so the export must resolve the link by this stored UUID, not by re-deriving one.
-}
supplierLink :: UUID
supplierLink = read "22222222-0000-4000-8000-000000000001"

{- | A non-nil UUID that no exported activity hashes to, so a consumer input
carrying it has no resolvable dataset number, a dangling link. Distinct from
'UUID.nil', which the guard treats as "no link".
-}
danglingLink :: UUID
danglingLink = read "99999999-0000-4000-8000-000000000099"

{- | Every supplier dataset number read back across a parser round-trip of
@sdb@. 'EcoSpold.Parser1.closeExchange' fills 'psSupplierLinks' (the 7th tuple
slot) for every technosphere input whose @number@ attribute is non-zero, i.e.
the supplier dataset number the writer must re-emit. A surviving link therefore
shows up here as the supplier's dataset number.
-}
roundTripSupplierLinks :: SimpleDatabase -> Either String [Int]
roundTripSupplierLinks sdb =
    case writeSimpleDatabase (canonicalWriterOptions exportDay) sdb of
        Left e -> Left (T.unpack e)
        Right txt ->
            case parseAllWithXeno (TE.encodeUtf8 txt) of
                Left err -> Left err
                Right results ->
                    concatMap claimedNumbers <$> sequence results
  where
    claimedNumbers :: ParsedDataset -> [Int]
    claimedNumbers ParsedDataset{pdActivity = act} =
        [n | TechnosphereExchange{techSupplierClaim = ClaimByDatasetNumber n} <- exchanges act]

-- ---------------------------------------------------------------------------
-- Order-insensitive observable projection of an activity, for semantic equality
-- ---------------------------------------------------------------------------

{- | Observable, UUID-free fingerprint of one exchange. Names come from the
flow tables; everything else is intrinsic to the exchange.
-}
data ExchangeView = ExchangeView
    { evKind :: !Text
    , evName :: !Text
    , evAmount :: !Double
    , evUnit :: !Text
    , evRole :: !Text
    , evLocation :: !Text
    , evCas :: !(Maybe Text)
    , evComment :: !(Maybe Text)
    }
    deriving (Eq, Ord, Show)

exchangeViews :: SimpleDatabase -> Activity -> [ExchangeView]
exchangeViews sdb = map (exchangeView sdb) . exchanges

exchangeView :: SimpleDatabase -> Exchange -> ExchangeView
exchangeView sdb ex = case ex of
    TechnosphereExchange{techFlowId = fid, techRole = role} ->
        base "tech" (techName fid) (roleText role)
    BiosphereExchange{bioFlowId = fid, bioDirection = dir} ->
        base "bio" (bioName fid) (dirText dir)
    WasteExchange{waFlowId = fid, waIsInput = isInput} ->
        base "waste" (wasteName fid) (if isInput then "input" else "output")
  where
    base kind nm role =
        ExchangeView
            { evKind = kind
            , evName = nm
            , evAmount = exchangeAmount ex
            , evUnit = maybe "" unitName (M.lookup (exchangeUnitId ex) (sdbUnits sdb))
            , evRole = role
            , evLocation = exchangeLocation ex
            , evCas = casOf ex
            , evComment = exchangeComment ex
            }
    techName fid = maybe "" tfName (M.lookup fid (sdbTechFlows sdb))
    bioName fid = maybe "" bfName (M.lookup fid (sdbBioFlows sdb))
    wasteName fid = maybe "" wfName (M.lookup fid (sdbWasteFlows sdb))
    casOf e = case e of
        TechnosphereExchange{techFlowId = fid} -> M.lookup fid (sdbTechFlows sdb) >>= statedCas . tfCAS
        BiosphereExchange{bioFlowId = fid} -> M.lookup fid (sdbBioFlows sdb) >>= statedCas . bfCAS
        WasteExchange{waFlowId = fid} -> M.lookup fid (sdbWasteFlows sdb) >>= statedCas . wfCAS
    roleText r = case r of
        ReferenceProduct -> "ref"
        ReferenceInput -> "ref"
        Coproduct -> "coproduct"
        AvoidedProduct -> "avoided"
        Input -> "input"
    dirText d = case d of
        Resource -> "resource"
        Emission -> "emission"

{- | An order-insensitive fingerprint of the whole database: per-activity
(name, location, unit, classification, sorted exchange views).
-}
data ActivityView = ActivityView
    { avName :: !Text
    , avLocation :: !Text
    , avUnit :: !Text
    , avClassification :: ![(Text, Text)]
    , avExchanges :: ![ExchangeView]
    }
    deriving (Eq, Ord, Show)

dbViews :: SimpleDatabase -> [ActivityView]
dbViews sdb =
    sort
        [ ActivityView
            { avName = activityName a
            , avLocation = activityLocation a
            , avUnit = activityUnit a
            , avClassification = M.toList (activityClassification a)
            , avExchanges = sort (exchangeViews sdb a)
            }
        | a <- M.elems (sdbActivities sdb)
        ]

-- ---------------------------------------------------------------------------
-- Parse helper: write → parse back into a SimpleDatabase
-- ---------------------------------------------------------------------------

-- | Every exchange of a database, order irrelevant to the assertions using it.
allExchanges :: SimpleDatabase -> [Exchange]
allExchanges = concatMap exchanges . M.elems . sdbActivities

roundTrip :: SimpleDatabase -> Either String SimpleDatabase
roundTrip sdb =
    case writeSimpleDatabase (canonicalWriterOptions exportDay) sdb of
        Left e -> Left (T.unpack e)
        Right txt ->
            case parseAllWithXeno (TE.encodeUtf8 txt) of
                Left err -> Left err
                Right results -> assembleSimpleDb <$> sequence results

{- | Unwrap the guard-returning writer for a fixture known to be exportable,
failing the test on an unexpected 'Left'.
-}
writeOk :: WriterOptions -> SimpleDatabase -> IO Text
writeOk opts sdb =
    either (\e -> expectationFailure (T.unpack e) >> pure "") pure $
        writeSimpleDatabase opts sdb

{- | What @xmllint@ says of a written file against the EcoSpold 1 schema,
nothing when it is valid. Missing @xmllint@ is a failure, not a skip: Brightway
refuses a whole file the schema refuses, and this check is what keeps the
writer inside it.
-}
schemaErrors :: Text -> IO String
schemaErrors xml = withSystemTempDirectory "ecospold1-schema-spec" $ \dir -> do
    let file = dir </> "export.xml"
    BC.writeFile file (TE.encodeUtf8 xml)
    xsd <- makeAbsolute "test-data/ecospold1-schemas/EcoSpold01Dataset.xsd"
    r <- try (readCreateProcessWithExitCode (proc "xmllint" ["--nonet", "--noout", "--schema", xsd, file]) "") :: IO (Either IOException (ExitCode, String, String))
    pure $ case r of
        Left e -> "xmllint could not run (install libxml2's xmllint): " <> show e
        Right (ExitSuccess, _, _) -> ""
        Right (ExitFailure _, _, err) -> err

-- | Build a full 'Database' from a 'SimpleDatabase' so we can score it.
buildDb :: SimpleDatabase -> IO Database
buildDb sdb = do
    result <-
        DB.buildDatabaseWithMatrices (BuildInputs defaultUnitConfig mempty ReadDeclared []) sdb
    case result of
        Left err -> fail ("buildDatabaseWithMatrices failed: " ++ T.unpack err)
        Right db -> pure db

{- | Direct inventory of the reference activity, keyed by biosphere flow NAME
(UUIDs are regenerated across a round-trip, names are invariant).
-}
inventoryByName :: Database -> IO (M.Map Text Double)
inventoryByName db = do
    let pid = 0 -- single-activity fixture
    inv <- either (fail . show) pure =<< Matrix.computeInventoryMatrix db pid
    pure $
        M.fromListWith
            (+)
            [ (bfName bf, amt)
            | (fid, amt) <- M.toList inv
            , Just bf <- [M.lookup fid (dbBioFlows db)]
            ]

-- ---------------------------------------------------------------------------
-- Spec
-- ---------------------------------------------------------------------------

spec :: Spec
spec = do
    describe "a line's distribution" $ do
        it "writes each line's distribution, which reads back around its amount" $ do
            sdb <- fixtureDb
            let spread = spreadEveryLine sdb
            back <- either fail pure (roundTrip spread)
            statedSpreads spread `shouldSatisfy` (not . null)
            statedSpreads back `shouldBe` statedSpreads spread
        it "is kept on lines merged into one when they share it, and dropped when they differ" $ do
            sdb <- fixtureDb
            let Right wide = lognormalSpread 2
                Right narrow = lognormalSpread 1.2
                twice spreads act = act{activityLines = pack $ concat [if exchangeIsProductOutput ex then [ex] else [withSpread s ex | s <- spreads] | ex <- exchanges act]}
                spreadsOn spreads = [s | w <- writtenDatasets (canonicalWriterOptions exportDay) (sdb{sdbActivities = M.map (twice spreads) (sdbActivities sdb)}), (_, ex) <- w1Lines w, not (exchangeIsProductOutput ex), s <- [exchangeSpread ex]]
            spreadsOn [Just wide, Just wide] `shouldSatisfy` (\spreads -> not (null spreads) && all (== Just wide) spreads)
            spreadsOn [Just wide, Just narrow] `shouldSatisfy` (\spreads -> not (null spreads) && all (== Nothing) spreads)
    describe "the EcoSpold 1 schema" $ do
        it "accepts a dataset citing its release, its version as the schema spells one or not" $
            forM_ [("2.2", "2.2"), ("2026 v1", "0.0")] $ \(stated, written) -> do
                let opts = (canonicalWriterOptions exportDay){woRelease = Just (Release "Inventory" stated Nothing), woLicence = LicenceStandard CC0}
                xml <- writeOk opts (linkedDb supplierLink)
                T.isInfixOf (" version=\"" <> written <> "\" internalVersion=\"" <> written <> "\" ") xml `shouldBe` True
                T.isInfixOf ("title=\"Inventory " <> stated <> "\"") xml `shouldBe` True
                T.isInfixOf "copyright=\"false\"" xml `shouldBe` True
                schemaErrors xml >>= (`shouldBe` "")

        it "accepts every database the writer writes" $ do
            parsed <- fixtureDb
            let databases =
                    [ ("parsed", parsed)
                    , ("linked", linkedDb supplierLink)
                    , ("avoided", avoidedDb)
                    , ("coproducts", coproductDb)
                    , ("tap water", tapWaterDb tapWaterU)
                    ]
            forM_ databases $ \(name, sdb) -> do
                xml <- writeOk (canonicalWriterOptions exportDay) sdb
                errs <- schemaErrors xml
                (name, errs) `shouldBe` (name :: String, "")

    -- A 0 is not a CAS number: a source with none leaves the field out.
    describe "a CAS number" $ do
        forM_ [("0", False), ("124-38-9", True)] $ \(cas, kept) ->
            it ("writes " <> T.unpack cas <> (if kept then "" else " as no CAS number")) $ do
                sdb <- fixtureDb
                let stated = sdb{sdbBioFlows = M.map (\f -> f{bfCAS = readCas cas}) (sdbBioFlows sdb)}
                xml <- writeOk (canonicalWriterOptions exportDay) stated
                (T.isInfixOf "CASNumber=" xml, T.isInfixOf ("CASNumber=\"" <> cas <> "\"") xml) `shouldBe` (kept, kept)

        it "writes a zero-padded number in its canonical spelling" $ do
            sdb <- fixtureDb
            let stated = sdb{sdbBioFlows = M.map (\f -> f{bfCAS = readCas "000124-38-9"}) (sdbBioFlows sdb)}
            xml <- writeOk (canonicalWriterOptions exportDay) stated
            T.isInfixOf "CASNumber=\"124-38-9\"" xml `shouldBe` True

        it "says it leaves out a text that is not a CAS number, a 0 or a wrong check digit included" $ do
            sdb <- fixtureDb
            let stated cas = sdb{sdbBioFlows = M.map (\f -> f{bfCAS = readCas cas}) (sdbBioFlows sdb)}
            forM_ ["64-17-5; 67-56-1", "0", "124-38-8"] $ \cas ->
                blockLines (canonicalWriterOptions exportDay) (stated cas) `shouldSatisfy` any (T.isInfixOf (": " <> cas))

    -- The input would carry its dataset's number, which its reference already carries.
    -- Brightway links a line to the dataset of the same name, category, unit and place.
    describe "a product and the inputs buying it" $ do
        let classified = (linkedDb supplierLink){sdbActivities = M.adjust (\a -> a{activityClassification = M.fromList [("Category", "chemicals"), ("SubCategory", "organics")]}) (supplierLink, supplierLink) (sdbActivities (linkedDb supplierLink))}
        it "carry the category of the dataset making it" $ do
            xml <- writeOk (canonicalWriterOptions exportDay) classified
            T.count " name=\"aaa supplier\" category=\"chemicals\" subCategory=\"organics\" " xml `shouldBe` 2

        it "carry a sub-category stated alone beside an empty category" $ do
            let subOnly = classified{sdbActivities = M.adjust (\a -> a{activityClassification = M.fromList [("SubCategory", "organics")]}) (supplierLink, supplierLink) (sdbActivities classified)}
            xml <- writeOk (canonicalWriterOptions exportDay) subOnly
            T.count " name=\"aaa supplier\" category=\"\" subCategory=\"organics\" " xml `shouldBe` 2

        it "write the same file once reloaded" $
            withSystemTempDirectory "classified" $ \dir -> do
                xml <- writeOk (canonicalWriterOptions exportDay) classified
                BC.writeFile (dir </> "export.xml") (TE.encodeUtf8 xml)
                loaded <- loadDatabaseWithLocationAliases (defaultLoadOptions defaultUnitConfig) dir
                fmap (writeSimpleDatabase (canonicalWriterOptions exportDay)) loaded `shouldBe` Right (Right xml)

    describe "a dataset buying its own product" $ do
        it "gives the input a number of its own, which the schema accepts" $ do
            xml <- writeOk (canonicalWriterOptions exportDay) selfBuyingDb
            schemaErrors xml >>= (`shouldBe` "")

        it "still buys from itself once reloaded" $
            withSystemTempDirectory "self-buying" $ \dir -> do
                xml <- writeOk (canonicalWriterOptions exportDay) selfBuyingDb
                BC.writeFile (dir </> "export.xml") (TE.encodeUtf8 xml)
                loaded <- loadDatabaseWithLocationAliases (defaultLoadOptions defaultUnitConfig) dir
                fmap fromItself loaded `shouldBe` Right [True]

    -- The schema gives a location 7 characters.
    describe "a place with a long name" $ do
        let placed place sdb = sdb{sdbActivities = M.map (\a -> a{activityLocation = place, activityLines = packExchanges [located place ex | ex <- exchanges a]}) (sdbActivities sdb)}
            located place ex = case ex of
                BiosphereExchange{} -> ex{bioLocation = LocationCode place}
                _ -> ex
        it "is written by its code, which the schema accepts" $ do
            sdb <- placed "Europe without Switzerland" <$> fixtureDb
            xml <- writeOk (canonicalWriterOptions exportDay) sdb
            T.isInfixOf "<geography location=\"RER-CH\" text=\"Europe without Switzerland\"/>" xml `shouldBe` True
            T.isInfixOf "location=\"Europe" xml `shouldBe` False
            schemaErrors xml >>= (`shouldBe` "")

        it "reads back from its code" $ do
            sdb <- placed "Europe without Switzerland" <$> fixtureDb
            fmap (\db -> nubOrd (concat [activityLocation a : map exchangeLocation (filter isBio (exchanges a)) | a <- M.elems (sdbActivities db)])) (roundTrip sdb)
                `shouldBe` Right ["Europe without Switzerland"]

        it "is named when a database spells a place as another's code" $ do
            sdb <- placed "RER-CH" <$> fixtureDb
            blockLines (canonicalWriterOptions exportDay) sdb `shouldSatisfy` any (T.isInfixOf "reads back as that other place")

        it "is written whole when it has no code, and named" $ do
            sdb <- placed "Somewhere far away" <$> fixtureDb
            xml <- writeOk (canonicalWriterOptions exportDay) sdb
            T.isInfixOf "<geography location=\"Somewhere far away\"/>" xml `shouldBe` True
            blockLines (canonicalWriterOptions exportDay) sdb `shouldSatisfy` any (T.isInfixOf "Somewhere far away")

    describe "a value longer than the schema allows" $ do
        it "is a note a reader that checks the schema refuses the file over, naming the dataset and the unit" $ do
            let db = linkedDb supplierLink
                ((_, product), act) = M.findMin (sdbActivities db)
                ironing = act{activityName = "Ironing, average, 1 min", activityUnit = "per minute spent ironing"}
            [(enLevel n, enItems n, enCount n) | n <- blockWarnings (canonicalWriterOptions exportDay) db{sdbActivities = M.fromList [((UUID.fromWords 0 0 0 9, product), ironing)]}, "255 characters" `T.isInfixOf` enSentence n]
                `shouldBe` [(Refused, ["Ironing, average, 1 min: per minute spent ironing"], 1)]

        it "is named" $ do
            let long = T.replicate 256 "n"
                renamed = (linkedDb supplierLink){sdbActivities = M.map (\a -> a{activityName = long}) (sdbActivities (linkedDb supplierLink))}
            blockLines (canonicalWriterOptions exportDay) renamed `shouldSatisfy` any (T.isInfixOf "255 characters")

        it "counts every dataset it concerns and names the first ten, in the order they are written" $ do
            let db = linkedDb supplierLink
                ((_, product), act) = M.findMin (sdbActivities db)
                long i = T.replicate 256 "n" <> T.pack (show (i :: Int))
                copies = M.fromList [((UUID.fromWords 0 0 0 (fromIntegral i), product), act{activityName = long i}) | i <- [10 .. 21]]
            case filter (T.isInfixOf "255 characters") (blockLines (canonicalWriterOptions exportDay) db{sdbActivities = sdbActivities db <> copies}) of
                [warning] -> do
                    T.isPrefixOf "EcoSpold 1: 12 " warning `shouldBe` True
                    map (T.takeWhile (/= ':') . T.strip) (drop 1 (T.lines warning)) `shouldBe` map long [10 .. 19]
                other -> expectationFailure ("expected one warning, got " <> show other)

    describe "a dataset giving one number to several lines" $
        it "is named, the schema refusing it" $ do
            sdb <- fixtureDb
            let twice a = a{activityLines = packExchanges (exchanges a ++ [ex{bioLocation = LocationCode "CH"} | ex@BiosphereExchange{} <- exchanges a])}
            blockLines (canonicalWriterOptions exportDay) sdb{sdbActivities = M.map twice (sdbActivities sdb)}
                `shouldSatisfy` any (T.isInfixOf "which the schema refuses")

    describe "escapeXmlAttr" $ do
        it "escapes the five metacharacters and newlines" $
            escapeXmlAttr "a<b>&\"'\n"
                `shouldBe` "a&lt;b&gt;&amp;&quot;&apos;&#10;"

        it "is a left-inverse of the parser's entity decoder (no double-escape)" $
            -- The lone & must become &amp; exactly once.
            escapeXmlAttr "Tom & Jerry" `shouldBe` "Tom &amp; Jerry"

    describe "formatDouble" $ do
        it "normalises negative zero" $
            formatDouble (-0.0) `shouldBe` "0.0"

        it "keeps a whole number parser-readable" $
            formatDouble 1.0 `shouldBe` "1.0"

    describe "writeSimpleDatabaseChunks" $ do
        it "concatenates to the file writeSimpleDatabase answers" $ do
            sdb <- fixtureDb
            (T.concat <$> writeSimpleDatabaseChunks (canonicalWriterOptions exportDay) sdb)
                `shouldBe` writeSimpleDatabase (canonicalWriterOptions exportDay) sdb

        it "is one chunk per dataset between the envelope's two halves" $
            (length <$> writeSimpleDatabaseChunks (canonicalWriterOptions exportDay) (linkedDb supplierLink))
                `shouldBe` Right 4

        it "refuses before there is a chunk, so nothing sends half a file" $
            writeSimpleDatabaseChunks (canonicalWriterOptions exportDay) (linkedDb danglingLink)
                `shouldSatisfy` isLeft

    describe "writeSimpleDatabase" $ do
        it "emits a well-formed EcoSpold1 document the parser accepts" $ do
            sdb <- fixtureDb
            xml <- writeOk (canonicalWriterOptions exportDay) sdb
            T.isInfixOf "<ecoSpold" xml `shouldBe` True
            case parseAllWithXeno (TE.encodeUtf8 xml) of
                Left err -> expectationFailure ("re-parse failed: " ++ err)
                Right results -> length results `shouldBe` 1

        it "names Volca as the generator of every dataset" $ do
            sdb <- fixtureDb
            xml <- writeOk (canonicalWriterOptions exportDay) sdb
            T.isInfixOf "<dataset number=\"1\" generator=\"Volca\" " xml `shouldBe` True

    -- Brightway's reader dereferences each of these on every dataset and
    -- stops on the first one missing.
    describe "the metadata a reader of the format needs" $ do
        it "writes every element Brightway reads" $ do
            xml <- writeOk (canonicalWriterOptions exportDay) (linkedDb supplierLink)
            forM_ ["<technology ", "<timePeriod", "<startDate>", "<endDate>", "<dataSetInformation ", "<source number=\"1\" ", "<dataEntryBy person=\"1\"/>", "<dataGeneratorAndPublication person=\"1\" ", "<person number=\"1\" "] $ \element ->
                (element, length (T.breakOnAll element xml)) `shouldBe` (element, 2)

        it "dates a dataset stating no date by the export, and says so" $ do
            xml <- writeOk (canonicalWriterOptions exportDay) (linkedDb supplierLink)
            T.isInfixOf " timestamp=\"2026-11-25T00:00:00\" version=" xml `shouldBe` True
            T.isInfixOf "<startDate>2026-01-01</startDate>" xml `shouldBe` True
            T.isInfixOf "<endDate>2026-12-31</endDate>" xml `shouldBe` True
            T.isInfixOf "The source states no creation date: the year of the export." xml `shouldBe` True

        it "dates a dataset by the day it was created" $ do
            xml <- writeOk (canonicalWriterOptions exportDay) (datedLinkedDb noDates{datesCreated = Just (fromGregorian 2011 6 30)})
            T.isInfixOf " timestamp=\"2011-06-30T00:00:00\" version=" xml `shouldBe` True
            T.isInfixOf "<startDate>2011-01-01</startDate>" xml `shouldBe` True
            T.isInfixOf "the year of the export" xml `shouldBe` False
            T.isInfixOf "<timePeriod dataValidForEntirePeriod=\"true\" text=\"The year the dataset was created.\">" xml `shouldBe` True

        -- The format reads back the creation alone: a dataset dated by another
        -- day would be dated by the export once read back and written again.
        forM_
            [ ("created", noDates{datesCreated = Just (fromGregorian 2007 3 1)})
            , ("revised", noDates{datesLastRevised = Just (fromGregorian 2015 6 30)})
            , ("stating an unnamed date", noDates{datesStated = Just (fromGregorian 2011 6 30)})
            , ("undated", noDates)
            ]
            $ \(shape, dates) ->
                it ("writes a dataset " <> shape <> " the same once read back") $ do
                    sdb <- fixtureDb
                    let dated = sdb{sdbActivities = M.map (\a -> a{activityDates = dates}) (sdbActivities sdb)}
                    f0 <- writeOk (canonicalWriterOptions exportDay) dated
                    case roundTrip dated of
                        Left err -> expectationFailure ("round-trip failed: " ++ err)
                        Right sdb' -> writeOk (canonicalWriterOptions exportDay) sdb' >>= (`shouldBe` f0)

        it "carries the technology the dataset describes" $ do
            let db = linkedDb supplierLink
                described = db{sdbActivities = M.map (\a -> a{activityDocumentation = [DocSection "Technology" "ring spinning"]}) (sdbActivities db)}
            xml <- writeOk (canonicalWriterOptions exportDay) described
            T.isInfixOf "<technology text=\"ring spinning\"/>" xml `shouldBe` True

    describe "the documentation a process states" $ do
        let reread sdb = either (fail . ("round-trip failed: " ++)) pure (roundTrip sdb)
            created = noDates{datesCreated = Just (fromGregorian 2011 6 30)}
            heldFor from to = noEdition{edReferenceYear = mkYear =<< from, edValidUntil = mkYear =<< to}
            stating dates edition sdb = sdb{sdbActivities = M.map (\a -> a{activityDates = dates, activityEdition = edition}) (sdbActivities sdb)}
            theActivity sdb = case M.elems (sdbActivities sdb) of
                [act] -> pure act
                acts -> fail (show (length acts) ++ " activities")
            writtenAgain = writeOk (canonicalWriterOptions exportDay)

        it "loses no section, and writes the same valid file once read back" $ do
            sdb <- documentedBy everySection <$> fixtureDb
            xml <- writtenAgain sdb
            back <- reread sdb
            lostFrom everySection back `shouldBe` []
            writtenAgain back >>= (`shouldBe` xml)
            schemaErrors xml >>= (`shouldBe` "")

        it "keeps the sections the format has a field for under their labels" $ do
            act <- theActivity =<< reread . documentedBy everySection =<< fixtureDb
            map docLabel (activityDocumentation act)
                `shouldBe` [includedProcessesLabel, geographyLabel, technologyLabel, timePeriodLabel, samplingLabel, extrapolationsLabel, productionVolumeLabel]

        it "names the sections written in the comment, and no other" $ do
            sdb <- documentedBy [DocSection technologyLabel "Spinning.", DocSection "Review" "By a person."] <$> fixtureDb
            map enItems (blockWarnings (canonicalWriterOptions exportDay) sdb) `shouldBe` [["Review (processes: 1)"]]

        it "reads no documentation back from a dataset stating none" $
            forM_ [noDates, created] $ \dates -> do
                act <- theActivity =<< reread . stating dates noEdition =<< fixtureDb
                activityDocumentation act `shouldBe` []

        it "reads no documentation back from the name it writes beside a place's code" $ do
            sdb <- fixtureDb
            let placed = sdb{sdbActivities = M.map (\a -> a{activityLocation = "Europe without Switzerland"}) (sdbActivities sdb)}
                section = DocSection geographyLabel "Alpine farms left out."
            bare <- theActivity =<< reread placed
            activityDocumentation bare `shouldBe` []
            xml <- writtenAgain (documentedBy [section] placed)
            back <- reread (documentedBy [section] placed)
            lostFrom [section] back `shouldBe` []
            writtenAgain back >>= (`shouldBe` xml)

        it "keeps the text of a period without taking the dates it makes up for the source's" $
            forM_ [noDates, created] $ \dates -> do
                let sections = [DocSection timePeriodLabel "Yearly averages."]
                sdb <- stating dates noEdition . documentedBy sections <$> fixtureDb
                xml <- writtenAgain sdb
                back <- reread sdb
                act <- theActivity back
                (activityDocumentation act, activityEdition act, activityDates act) `shouldBe` (sections, noEdition, dates)
                writtenAgain back >>= (`shouldBe` xml)

        it "writes the years the data holds for, whichever way its text opens on them, and once" $
            forM_ [("2012-03-01+01:00 - 2023-06-30+02:00 Yearly averages.", "2012-03-01", "2023-06-30"), ("2012-02 - 2023-04 Yearly averages.", "2012-02-01", "2023-04-30"), ("2012 - 2023 Yearly averages.", "2012-01-01", "2023-12-31"), ("2012-03-01 - 2023-06-30 Yearly averages.", "2012-03-01", "2023-06-30"), ("Yearly averages.", "2012-01-01", "2023-12-31")] $ \(text, start, end) ->
                forM_ [noDates, created] $ \dates -> do
                    let years = heldFor (Just 2012) (Just 2023)
                    sdb <- stating dates years . documentedBy [DocSection timePeriodLabel text] <$> fixtureDb
                    xml <- writtenAgain sdb
                    back <- reread sdb
                    act <- theActivity back
                    (activityDocumentation act, activityEdition act, activityDates act)
                        `shouldBe` ([DocSection timePeriodLabel (start <> " - " <> end <> " Yearly averages.")], years, dates)
                    writtenAgain back >>= (`shouldBe` xml)

        it "leaves whole a text that opens on a year without being a date" $ do
            sdb <- stating created (heldFor (Just 2010) Nothing) . documentedBy [DocSection timePeriodLabel "2010 and after"] <$> fixtureDb
            xml <- writtenAgain sdb
            T.isInfixOf " text=\"2010 and after\"" xml `shouldBe` True
            T.isInfixOf "<startDate>2010-01-01</startDate>" xml `shouldBe` True

        it "leaves out whole, and names, a section longer than the schema's 32000 characters" $ do
            let long label n = DocSection label (T.replicate n "a")
                leftOut sdb = [enItems n | n <- blockWarnings (canonicalWriterOptions exportDay) sdb, T.isInfixOf "32000" (enSentence n)]
                name = "electricity production"
            sdb <- fixtureDb
            -- The comment of the fixture and the label take of the room there is.
            forM_
                [ ([long technologyLabel 32000], [])
                , ([long technologyLabel 32001], [[name <> ": Technology"]])
                , ([long "Review" (32000 - T.length "A comment\nReview: ")], [])
                , ([long "Review" (32001 - T.length "A comment\nReview: ")], [[name <> ": Review"]])
                , ([long "Review" 32000, DocSection "Sources" "A book."], [[name <> ": Review"]])
                ]
                $ \(sections, said) -> do
                    let documented = documentedBy sections sdb
                    leftOut documented `shouldBe` said
                    xml <- writtenAgain documented
                    schemaErrors xml >>= (`shouldBe` "")
                    T.isInfixOf "A book." xml `shouldBe` any ((== "A book.") . docText) sections

    -- EcoSpold 1 has one name per dataset, which a reader linking by name
    -- matches an input on: the product's name, when it differs, is lost.
    describe "one name per dataset" $ do
        it "names a product, and the inputs buying it, after the activity making it" $ do
            xml <- writeOk (canonicalWriterOptions exportDay) (tapWaterDb (read "55555555-0000-4000-8000-000000000002"))
            T.isInfixOf "name=\"tap water\"" xml `shouldBe` False
            length (T.breakOnAll "name=\"aaa tap water\"" xml) `shouldBe` 5

        it "says how many products it renamed" $
            map noteLines (renamedProducts (tapWaterDb (read "55555555-0000-4000-8000-000000000002")))
                `shouldBe` ["EcoSpold 1 gives a dataset one name: 2 products are written under their dataset's name, \"tap water\" as \"aaa tap water\" first."]

        it "names the datasets of one activity after their coproduct and the activity" $ do
            xml <- writeOk (canonicalWriterOptions exportDay) coproductDb
            forM_ ["name=\"aaa product a, from aaa supplier\"", "name=\"aaa product b, from aaa supplier\""] $ \name ->
                (name, T.isInfixOf name xml) `shouldBe` (name, True)
            map noteLines (renamedProducts coproductDb)
                `shouldBe` ["EcoSpold 1 gives a dataset one name: 2 products are written under their dataset's name, \"aaa product a\" as \"aaa product a, from aaa supplier\" first."]

        it "does not repeat the name of an activity its product shares" $ do
            let same f = if tfName f == "aaa product a" then f{tfName = "aaa supplier"} else f
            xml <- writeOk (canonicalWriterOptions exportDay) coproductDb{sdbTechFlows = M.map same (sdbTechFlows coproductDb)}
            T.isInfixOf "name=\"aaa supplier\"" xml `shouldBe` True
            T.isInfixOf "aaa supplier, from aaa supplier" xml `shouldBe` False

        -- Named after their coproduct alone, the two biogas datasets shared a
        -- name and a place, and the reader, which tells activities apart by
        -- them, read both back as one.
        it "tells apart two activities making one coproduct at one place" $ do
            xml <- writeOk (canonicalWriterOptions exportDay) twinsDb
            forM_ ["name=\"biogas, from aaa digestion\"", "name=\"biogas, from bbb digestion\""] $ \name ->
                (name, T.isInfixOf name xml) `shouldBe` (name, True)
            fmap (M.size . sdbActivities) (roundTrip twinsDb) `shouldBe` Right 6
            -- Datasets 1 and 2 are the biogas of aaa and of bbb, numbered by name.
            roundTripSupplierLinks twinsDb `shouldBe` Right [1, 2]

        it "warns of a dataset written under the name and place of another" $ do
            let renamed a = if activityName a == "ccc engine" then a{activityName = "biogas, from aaa digestion"} else a
                clash = twinsDb{sdbActivities = M.map renamed (sdbActivities twinsDb)}
                warned = filter (T.isInfixOf "share their name and place") . blockLines (canonicalWriterOptions exportDay)
            warned twinsDb `shouldBe` []
            warned clash `shouldBe` ["EcoSpold 1: 2 datasets share their name and place with another, so a reader, which tells datasets apart by them, reads them back as one:\n  biogas, from aaa digestion @ GLO (aaa digestion)\n  biogas, from aaa digestion @ GLO (biogas, from aaa digestion)"]

        it "writes the datasets of two activities making one coproduct the same once read back" $ do
            -- The buyers are left out: a load links them, not the parser.
            let suppliers = twinsDb{sdbActivities = M.filter (not . T.isSuffixOf "engine" . activityName) (sdbActivities twinsDb)}
            f0 <- writeOk (canonicalWriterOptions exportDay) suppliers
            case roundTrip suppliers of
                Left err -> expectationFailure ("round-trip failed: " ++ err)
                Right sdb' -> writeOk (canonicalWriterOptions exportDay) sdb' >>= (`shouldBe` f0)

        it "numbers coproduct datasets the same once read back under the names written" $ do
            -- The row keyed first makes the product named last.
            let swapped = coproductDb{sdbActivities = M.filter ((== "aaa supplier") . activityName) (sdbActivities coproductDb), sdbTechFlows = M.map swap (sdbTechFlows coproductDb)}
                swap f = f{tfName = fromMaybe (tfName f) (lookup (tfName f) [("aaa product a", "aaa product b"), ("aaa product b", "aaa product a")])}
            f0 <- writeOk (canonicalWriterOptions exportDay) swapped
            case roundTrip swapped of
                Left err -> expectationFailure ("round-trip failed: " ++ err)
                Right sdb' -> writeOk (canonicalWriterOptions exportDay) sdb' >>= (`shouldBe` f0)

        it "names an avoided product bought inside the file after its maker's dataset, under that dataset's number" $ do
            xml <- writeOk (canonicalWriterOptions exportDay) avoidedDb
            T.isInfixOf "name=\"aaa product\"" xml `shouldBe` False
            length (T.breakOnAll "number=\"1\" name=\"aaa supplier\"" xml) `shouldBe` 2
            roundTripSupplierLinks avoidedDb `shouldBe` Right [1]

    -- The format keeps the day a dataset was created; the other two have no
    -- place in it and are not passed off as that one.
    describe "dates" $ do
        it "writes the version a dataset states, which reads back the same" $ do
            sdb <- fixtureDb
            let stated = mkDatasetVersion 2 20 0
            case roundTrip sdb{sdbActivities = M.map (\a -> a{activityEdition = noEdition{edVersion = stated}}) (sdbActivities sdb)} of
                Left err -> expectationFailure ("round-trip failed: " ++ err)
                Right sdb' -> map (edVersion . activityEdition) (M.elems (sdbActivities sdb')) `shouldSatisfy` (\vs -> not (null vs) && all (== stated) vs)

        it "reads back no version from a dataset stating none, and the major and minor parts of one with an internal version" $ do
            sdb <- fixtureDb
            forM_ [(Nothing, Nothing), (mkDatasetVersion 2 1 3, mkDatasetVersion 2 1 0)] $ \(stated, back) ->
                case roundTrip sdb{sdbActivities = M.map (\a -> a{activityEdition = noEdition{edVersion = stated}}) (sdbActivities sdb)} of
                    Left err -> expectationFailure ("round-trip failed: " ++ err)
                    Right sdb' -> map (edVersion . activityEdition) (M.elems (sdbActivities sdb')) `shouldSatisfy` (\vs -> not (null vs) && all (== back) vs)

        -- The period the writer states is the year of a date, not the years the data holds for.
        it "reads back no year of data from the period it dated itself, by the creation or by the export" $ do
            sdb <- fixtureDb
            forM_ [noDates{datesCreated = Just (fromGregorian 2011 6 30)}, noDates] $ \dates ->
                case roundTrip sdb{sdbActivities = M.map (\a -> a{activityDates = dates}) (sdbActivities sdb)} of
                    Left err -> expectationFailure ("round-trip failed: " ++ err)
                    Right sdb' -> [(edReferenceYear e, edValidUntil e) | e <- map activityEdition (M.elems (sdbActivities sdb'))] `shouldSatisfy` (\ys -> not (null ys) && all (== (Nothing, Nothing)) ys)

        it "round-trips the creation date" $ do
            sdb <- fixtureDb
            let created = noDates{datesCreated = Just (fromGregorian 2011 6 30)}
                dated = sdb{sdbActivities = M.map (\a -> a{activityDates = created{datesStated = Just (fromGregorian 2019 1 1)}}) (sdbActivities sdb)}
            case roundTrip dated of
                Left err -> expectationFailure ("round-trip failed: " ++ err)
                Right sdb' -> map activityDates (M.elems (sdbActivities sdb')) `shouldSatisfy` (\ds -> not (null ds) && all (== created) ds)

    describe "round-trip (a) idempotence modulo volatile metadata" $
        it "write . parse . write == write (canonical)" $ do
            sdb <- fixtureDb
            f0 <- writeOk (canonicalWriterOptions exportDay) sdb
            case parseAllWithXeno (TE.encodeUtf8 f0) of
                Left err -> expectationFailure ("re-parse failed: " ++ err)
                Right results -> case sequence results of
                    Left err -> expectationFailure ("dataset failed: " ++ err)
                    Right datasets -> do
                        let sdb' = assembleSimpleDb datasets
                        f1 <- writeOk (canonicalWriterOptions exportDay) sdb'
                        f1 `shouldBe` f0

    describe "round-trip (b) semantic equality (order-insensitive)" $
        it "parse(write(D)) reproduces the observable structure of D, its product named after its activity" $ do
            -- The fixture's product, "electricity, high voltage", is made by
            -- "electricity production": the one name EcoSpold 1 keeps.
            sdb <- fixtureDb
            let named v = v{avExchanges = sort [if evRole e == "ref" then e{evName = avName v} else e | e <- avExchanges v]}
            case roundTrip sdb of
                Left err -> expectationFailure ("round-trip failed: " ++ err)
                Right sdb' -> dbViews sdb' `shouldBe` map named (dbViews sdb)

    describe "round-trip (c) score-equivalence" $
        it "yields the same direct biosphere inventory within tolerance" $ do
            sdb <- fixtureDb
            case roundTrip sdb of
                Left err -> expectationFailure ("round-trip failed: " ++ err)
                Right sdb' -> do
                    db0 <- buildDb sdb
                    db1 <- buildDb sdb'
                    inv0 <- inventoryByName db0
                    inv1 <- inventoryByName db1
                    M.keys inv1 `shouldBe` M.keys inv0
                    -- Relative tolerance with an absolute floor, so the check
                    -- holds across magnitudes rather than only near unity.
                    let near a b = abs (a - b) <= 1e-9 * max 1 (max (abs a) (abs b))
                    and (M.elems (M.intersectionWith near inv0 inv1)) `shouldBe` True
                    M.null inv0 `shouldBe` False

    describe "supplier links (multi-dataset)" $ do
        it "re-emits a resolved supplier link as the supplier's dataset number" $
            -- "aaa supplier" sorts first → dataset 1; the consumer's input links
            -- to its stored UUID (which differs from generateActivityUUIDFromActivity),
            -- so the index must key on the stored UUID for the parser to read its
            -- number attribute back as 1.
            roundTripSupplierLinks (linkedDb supplierLink) `shouldBe` Right [1]

        it "passes the export-boundary check when the link targets an exported dataset" $
            checkEcoSpold1Exportable (canonicalWriterOptions exportDay) (linkedDb supplierLink) `shouldBe` Right ()

        it "rejects a dangling supplier link rather than emitting a wrong dataset number" $
            -- The link targets a UUID not among the exported datasets, so its
            -- dataset number is unknown; fail loudly instead of mislabelling it.
            checkEcoSpold1Exportable (canonicalWriterOptions exportDay) (linkedDb danglingLink) `shouldSatisfy` isLeft

        it "names the coproduct the link asks for, not the activity's last row" $
            -- The supplier is allocated into two datasets sharing one activity
            -- UUID; the consumer's input names the first. Keyed on the activity
            -- UUID alone the index kept only the second, and the parser read the
            -- link back as a link to the other coproduct.
            roundTripSupplierLinks coproductDb `shouldBe` Right [1]

        it "passes the export-boundary check for a link naming one coproduct" $
            checkEcoSpold1Exportable (canonicalWriterOptions exportDay) coproductDb `shouldBe` Right ()

        forM_ [("its own product", read "55555555-0000-4000-8000-000000000002"), ("the same product", tapWaterU)] $ \(shape, nlWaterU) ->
            it ("places an input where its linked maker is, the other maker's water being " <> shape) $ do
                -- A reader holding the consumer alone links it by name and
                -- location: with no location it took either tap water.
                out <- writeOk (canonicalWriterOptions exportDay) (tapWaterDb nlWaterU)
                let bought l = "name=\"aaa tap water\"" `T.isInfixOf` l && "meanValue=\"0.07\"" `T.isInfixOf` l
                filter ("location=\"IT\"" `T.isInfixOf`) (filter bought (T.lines out)) `shouldSatisfy` ((== 1) . length)
                let inputs db = [techLocation e | e@TechnosphereExchange{techRole = Input} <- allExchanges db]
                (inputs <$> roundTrip (tapWaterDb nlWaterU)) `shouldBe` Right [LocationCode "IT"]

        it "preserves a linked input semantically across a write→parse round-trip" $ do
            -- SimpleDatabase carries no supplier link, so a bare re-parse can't
            -- reproduce the raw dataset-number byte-for-byte (the module doc's
            -- linked-input caveat). What must survive, and does, is the
            -- semantic content the loader re-links on: flow name, amount, role,
            -- unit. The idempotence test (a) uses an unlinked fixture, so this is
            -- the only check that exercises a linked input end to end. The
            -- input comes back placed where its supplier is.
            let placed v = v{avExchanges = sort [if evRole e == "input" then e{evLocation = "GLO"} else e | e <- avExchanges v]}
            (dbViews <$> roundTrip (linkedDb supplierLink))
                `shouldBe` Right (map placed (dbViews (linkedDb supplierLink)))

    describe "flow tables across a multi-dataset round-trip" $ do
        it "keeps one substance one flow and two same-named products apart" $
            case parseAllWithXeno sharedFlowXml >>= sequence of
                Left err -> expectationFailure ("fixture parse failed: " ++ err)
                Right datasets -> do
                    let sdb = assembleSimpleDb datasets
                        sizes db = (M.size (sdbBioFlows db), M.size (sdbTechFlows db))
                    sizes sdb `shouldBe` (1, 3)
                    (sizes <$> roundTrip sdb) `shouldBe` Right (1, 3)

    describe "empty database" $ do
        it "writes a well-formed, dataset-free document the parser accepts" $ do
            xml <- writeOk (canonicalWriterOptions exportDay) emptyDb
            case parseAllWithXeno (TE.encodeUtf8 xml) of
                Left err -> expectationFailure ("re-parse failed: " ++ err)
                Right results -> length results `shouldBe` 0

        it "is exportable" $
            checkEcoSpold1Exportable (canonicalWriterOptions exportDay) emptyDb `shouldBe` Right ()

    describe "escaping / unicode" $
        it "round-trips XML metacharacters, newlines, and non-ASCII in names" $ do
            -- The \r and \n exercise the &#13; / &#10; numeric entities end to
            -- end (escapeXmlAttr → parser's decodeXmlEntities), not just at the
            -- byte level the escapeXmlAttr unit test covers.
            let nm = "Cu <ore> & «café»\r\n95% — 1\"" :: Text
                prodU = read "44444444-0000-4000-8000-000000000001" :: UUID
                sdb = soloDb nm prodU [] M.empty M.empty M.empty
            case roundTrip sdb of
                Left err -> expectationFailure ("round-trip failed: " ++ err)
                Right sdb' -> map activityName (M.elems (sdbActivities sdb')) `shouldBe` [nm]

    -- EcoSpold1 has no third flow class, so a waste exchange is written as the
    -- technosphere or biosphere row that keeps its meaning: an input names its
    -- treatment the way a technosphere input does, an output that names none is
    -- an elementary flow, and an output that names one cannot be written at all.
    describe "Final waste flows" $ do
        it "writes an unlinked waste output as an elementary flow of medium waste" $ do
            let prodU = read "55555555-0000-4000-8000-000000000001" :: UUID
                wasteU = read "55555555-0000-4000-8000-0000000000a0" :: UUID
                wasteEx = WasteExchange wasteU 0.3 kgUnit False Nothing ClaimByProduct "" Nothing Nothing Nothing Nothing
                wastes = M.singleton wasteU (WasteFlow wasteU "spent solvent" kgUnit M.empty CasAbsent Nothing)
                sdb = soloDb "solvent user" prodU [wasteEx] M.empty M.empty wastes
            case roundTrip sdb of
                Left err -> expectationFailure ("round-trip failed: " ++ err)
                Right sdb' -> do
                    map bfName (M.elems (sdbBioFlows sdb')) `shouldBe` ["spent solvent"]
                    map bfCompartment (M.elems (sdbBioFlows sdb'))
                        `shouldBe` [Just (Compartment Waste Nothing)]
                    M.size (sdbWasteFlows sdb') `shouldBe` 0
                    let directions = [d | BiosphereExchange{bioDirection = d} <- allExchanges sdb']
                    directions `shouldBe` [Emission]

        it "writes a waste input as a technosphere input" $ do
            let prodU = read "55555555-0000-4000-8000-000000000002" :: UUID
                wasteU = read "55555555-0000-4000-8000-0000000000a1" :: UUID
                wasteEx = WasteExchange wasteU 0.3 kgUnit True Nothing ClaimByProduct "" Nothing Nothing Nothing Nothing
                wastes = M.singleton wasteU (WasteFlow wasteU "spent solvent" kgUnit M.empty CasAbsent Nothing)
                sdb = soloDb "solvent user" prodU [wasteEx] M.empty M.empty wastes
            case roundTrip sdb of
                Left err -> expectationFailure ("round-trip failed: " ++ err)
                Right sdb' -> do
                    let roles = [r | TechnosphereExchange{techRole = r} <- allExchanges sdb']
                    roles `shouldBe` [ReferenceProduct, Input]
                    M.size (sdbBioFlows sdb') `shouldBe` 0

        it "rejects a waste output that names the treatment it goes to" $ do
            -- The number attribute names a supplier only on an input, so the
            -- link would have to be dropped and the row would come back as
            -- waste nothing treats.
            let prodU = read "55555555-0000-4000-8000-000000000003" :: UUID
                wasteU = read "55555555-0000-4000-8000-0000000000a2" :: UUID
                treatU = read "55555555-0000-4000-8000-0000000000b2" :: UUID
                wasteEx = WasteExchange wasteU 0.3 kgUnit False (Just treatU) (ClaimById treatU) "" Nothing Nothing Nothing Nothing
                wastes = M.singleton wasteU (WasteFlow wasteU "spent solvent" kgUnit M.empty CasAbsent Nothing)
                sdb = soloDb "solvent user" prodU [wasteEx] M.empty M.empty wastes
            checkEcoSpold1Exportable (canonicalWriterOptions exportDay) sdb `shouldSatisfy` isLeft

        it "rejects a waste input whose treatment is not exported alongside it" $ do
            -- Same rule as a technosphere input: the writer can only emit a
            -- supplier number for a row that is in the export.
            let prodU = read "55555555-0000-4000-8000-000000000004" :: UUID
                wasteU = read "55555555-0000-4000-8000-0000000000a3" :: UUID
                treatU = read "55555555-0000-4000-8000-0000000000b3" :: UUID
                wasteEx = WasteExchange wasteU 0.3 kgUnit True (Just treatU) (ClaimById treatU) "" Nothing Nothing Nothing Nothing
                wastes = M.singleton wasteU (WasteFlow wasteU "spent solvent" kgUnit M.empty CasAbsent Nothing)
                sdb = soloDb "solvent user" prodU [wasteEx] M.empty M.empty wastes
            checkEcoSpold1Exportable (canonicalWriterOptions exportDay) sdb `shouldSatisfy` isLeft

    describe "non-finite amounts" $
        it "rejects an Infinity exchange amount rather than exporting it as 0.0" $ do
            let prodU = read "66666666-0000-4000-8000-000000000001" :: UUID
                bioU = read "66666666-0000-4000-8000-0000000000c0" :: UUID
                bioEx = BiosphereExchange bioU (1 / 0) kgUnit Emission "" Nothing Nothing Nothing Nothing
                bios = M.singleton bioU (BiosphereFlow bioU "Carbon dioxide" kgUnit M.empty CasAbsent Nothing Nothing)
                sdb = soloDb "leaky process" prodU [bioEx] M.empty bios M.empty
            checkEcoSpold1Exportable (canonicalWriterOptions exportDay) sdb `shouldSatisfy` isLeft

    describe "reference input (treatment process)" $
        it "rejects a ReferenceInput rather than flipping it to a reference product" $ do
            -- EcoSpold1 has no marker for a reference input; emitting outputGroup 0
            -- would re-parse it as a reference product (input → output flip).
            let prodU = read "77777777-0000-4000-8000-000000000001" :: UUID
                refInU = read "77777777-0000-4000-8000-0000000000a0" :: UUID
                refInEx = TechnosphereExchange refInU 1.0 kgUnit ReferenceInput Nothing ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing
                techs = M.singleton refInU (TechnosphereFlow refInU "waste to treat" kgUnit M.empty CasAbsent Nothing)
                sdb = soloDb "treatment process" prodU [refInEx] techs M.empty M.empty
            checkEcoSpold1Exportable (canonicalWriterOptions exportDay) sdb `shouldSatisfy` isLeft

    describe "numeric round-trip" $
        it "round-trips a small-exponent amount without scientific-notation loss" $ do
            -- show 3.3e-20 emits scientific notation that re-reads lossily;
            -- showFFloatTrim keeps it value-identical across the round-trip.
            let prodU = read "88888888-0000-4000-8000-000000000001" :: UUID
                bioU = read "88888888-0000-4000-8000-0000000000c0" :: UUID
                bioEx = BiosphereExchange bioU 3.3e-20 kgUnit Emission "" Nothing Nothing Nothing Nothing
                bios = M.singleton bioU (BiosphereFlow bioU "dioxin" kgUnit M.empty CasAbsent Nothing Nothing)
                sdb = soloDb "trace emitter" prodU [bioEx] M.empty bios M.empty
            case roundTrip sdb of
                Left err -> expectationFailure ("round-trip failed: " ++ err)
                Right sdb' ->
                    concatMap (exchangeViews sdb') (M.elems (sdbActivities sdb'))
                        `shouldSatisfy` any ((== 3.3e-20) . evAmount)

    describe "subnormal amounts" $
        it "accepts a subnormal amount, which round-trips through the correctly-rounded reader" $ do
            -- 5e-324 is finite and re-parses exactly through Amount.readAmount
            -- (Data.Text.Read.double used to lose it to 0), so it is faithfully
            -- representable and the guard must not reject it.
            let prodU = read "aaaa0000-0000-4000-8000-000000000001" :: UUID
                bioU = read "aaaa0000-0000-4000-8000-0000000000c0" :: UUID
                bioEx = BiosphereExchange bioU 5e-324 kgUnit Emission "" Nothing Nothing Nothing Nothing
                bios = M.singleton bioU (BiosphereFlow bioU "trace" kgUnit M.empty CasAbsent Nothing Nothing)
                sdb = soloDb "subnormal emitter" prodU [bioEx] M.empty bios M.empty
            checkEcoSpold1Exportable (canonicalWriterOptions exportDay) sdb `shouldSatisfy` isRight

    describe "general comment (activity description)" $
        it "re-imports a multi-paragraph description as one joined paragraph" $ do
            -- generalComment is a single ES1 attribute, so paragraph cardinality
            -- does not round-trip: the joined text survives, but the parser reads
            -- it back as one element. This pins that documented behaviour.
            let prodU = read "cccc0000-0000-4000-8000-000000000001" :: UUID
                ref = TechnosphereExchange prodU 1.0 kgUnit ReferenceProduct Nothing ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing
                act =
                    Activity
                        "documented process"
                        ["first paragraph", "second paragraph"]
                        []
                        M.empty
                        M.empty
                        "GLO"
                        LocationDeclared
                        "kg"
                        (packExchanges [ref])
                        M.empty
                        Nothing
                        Nothing
                        Nothing
                        noDates
                        noEdition
                        noQualityRating
                sdb =
                    SimpleDatabase
                        { sdbActivities = M.singleton (prodU, prodU) act
                        , sdbTechFlows = M.singleton prodU (TechnosphereFlow prodU "documented process" kgUnit M.empty CasAbsent Nothing)
                        , sdbBioFlows = M.empty
                        , sdbWasteFlows = M.empty
                        , sdbUnits = units1
                        , sdbDocumentation = noDocumentation
                        , sdbParameters = M.empty
                        , sdbProductSystems = []
                        , sdbReferenceConvention = SignedReferences
                        }
            case roundTrip sdb of
                Left err -> expectationFailure ("round-trip failed: " ++ err)
                Right sdb' ->
                    map activityDescription (M.elems (sdbActivities sdb'))
                        `shouldBe` [["first paragraph\nsecond paragraph"]]

-- | The warnings of an export as the lines a client of the old header reads.
blockLines :: WriterOptions -> SimpleDatabase -> [Text]
blockLines options = map noteLines . blockWarnings options
