{-# LANGUAGE OverloadedStrings #-}

{- | A SimaPro name can bake the flow's unit into the name ("Gas, natural\/m3").
'normalizeName' strips that suffix so a lone variant can borrow its base
resource's CF – but when the method itself ships one row PER unit variant
(\/kg 43.1 vs \/m3 34.5: same substance, different densities), the collapsed
name key crowns a single winner and the losing variant's flow reads a
dimensionally incompatible CF, whose unit conversion silently zeroes the score.

'mtUnitVariantCF' keys those rows by their full (suffix-preserving) name so
each suffixed flow finds the row declared in its own unit. A flow named without
its unit ("Gas, natural, in ground", in m3) finds there the row of its unit's
dimension, when the collapsed name crowned a row it cannot convert from.
-}
module UnitVariantCFSpec (spec) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy.Encoding as TLE
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import SubstanceRegistry (Cas (..))
import Test.Hspec

import Method.Mapping (MatchStrategy (..), MethodTables, Resolution (..), RungId (..), RungOutcome (..), buildMethodTables, cascadeTrail, cfValue, lookupCFForFlow)
import Method.Types (Compartment (..), FlowDirection (..), MethodCF (..))
import Types (
    BiosphereFlow (..),
    Medium (..),
    Unit (..),
    UnitDB,
 )
import qualified Types as VT
import UnitConversion (UnitConfig, buildFromCSV, defaultUnitConfig)

mkUUID :: Integer -> UUID
mkUUID n = UUID.fromWords64 (fromIntegral n) 0

mkCF :: Integer -> Text -> Text -> Double -> MethodCF
mkCF ref name unit val =
    MethodCF
        { mcfFlowRef = mkUUID ref
        , mcfFlowName = name
        , mcfDirection = Input
        , mcfValue = val
        , mcfCompartment = Just (Compartment "resource" "" "")
        , mcfCAS = CasAbsent
        , mcfUnit = unit
        , mcfConsumerLocation = Nothing
        }

-- | Move a row to a named subcompartment ('mkCF' writes the unspecified one).
inSub :: Text -> MethodCF -> MethodCF
inSub sub cf = cf{mcfCompartment = Just (Compartment "resource" sub "")}

mkFlow :: Integer -> Text -> BiosphereFlow
mkFlow i name = mkFlowAt i name Nothing

-- | 'mkFlow' emitted at a named subcompartment.
mkFlowAt :: Integer -> Text -> Maybe Text -> BiosphereFlow
mkFlowAt i name sub =
    BiosphereFlow
        { bfId = mkUUID i
        , bfName = name
        , bfUnitId = mkUUID 0
        , bfSynonyms = M.empty
        , bfCAS = CasAbsent
        , bfSubstanceId = Nothing
        , bfCompartment = Just (VT.Compartment NaturalResource sub)
        }

isAmbiguous :: Maybe RungOutcome -> Bool
isAmbiguous (Just RungAmbiguous) = True
isAmbiguous _ = False

lookupFor :: MethodTables -> BiosphereFlow -> Maybe Double
lookupFor tables flow = cfValue <$> lookupCFForFlow units tables (bfId flow) (Just flow)

-- | A flow declared in the unit of that id ('units').
inUnit :: Integer -> BiosphereFlow -> BiosphereFlow
inUnit u flow = flow{bfUnitId = mkUUID u}

-- | Ids 1 to 3 name kg, m3 and m³; id 0, the default of 'mkFlow', names none.
units :: UnitDB
units = M.fromList [(mkUUID i, Unit (mkUUID i) n n "") | (i, n) <- [(1, "kg"), (2, "m3"), (3, "m³")]]

volumes :: UnitConfig
volumes = either (error . ("test unit table: " <>) . T.unpack) id (buildFromCSV (TLE.encodeUtf8 "name,dimension,factor\nkg,mass,1.0\nm3,volume,1.0\nm³,volume,1.0\nSm3,volume,1.0\n"))

-- | Tables built with a unit table that knows volumes.
tablesOf :: [(MethodCF, Maybe Resolution)] -> MethodTables
tablesOf = buildMethodTables mempty volumes M.empty

-- | A flow named without its unit, the way most databases name it.
bareGas :: BiosphereFlow
bareGas = mkFlow 3 "Gas, natural, in ground"

kgFlow, m3Flow :: BiosphereFlow
kgFlow = mkFlow 1 "Gas, natural/kg"
m3Flow = mkFlow 2 "Gas, natural/m3"

-- The method ships one row per unit variant. The /kg row UUID-matched its flow;
-- the /m3 row name-matched – after suffix collapse both compete for the one
-- "gas natural" name key, which is exactly the failure this spec pins.
perUnitTables :: MethodTables
perUnitTables =
    tablesOf
        [ (mkCF 1 "Gas, natural/kg" "kg" 43.1, Just (Resolution kgFlow ByUUID))
        , (mkCF 20 "Gas, natural/m3" "m3" 34.5, Just (Resolution m3Flow ByName))
        ]

-- The same rows, the /m3 one crowned on the collapsed name this time.
m3CrownedTables :: MethodTables
m3CrownedTables =
    tablesOf
        [ (mkCF 1 "Gas, natural/kg" "kg" 43.1, Just (Resolution kgFlow ByName))
        , (mkCF 20 "Gas, natural/m3" "m3" 34.5, Just (Resolution m3Flow ByUUID))
        ]

spec :: Spec
spec = describe "per-unit method rows (unit-suffixed homonyms)" $ do
    it "serves each unit variant the row declared in its own unit" $ do
        lookupFor perUnitTables m3Flow `shouldBe` Just 34.5
        lookupFor perUnitTables kgFlow `shouldBe` Just 43.1

    it "keeps the collapsed-name winner for a flow whose unit is unknown" $
        -- No unit to compare with: the bare name keeps today's collapsed-key winner.
        lookupFor perUnitTables (mkFlow 3 "Gas, natural") `shouldBe` Just 43.1

    it "serves a flow named without its unit the row written in that unit" $ do
        -- The collapsed name crowns the /kg row, which a flow in m3 cannot
        -- convert from: it would score 0.
        lookupFor perUnitTables (inUnit 2 bareGas) `shouldBe` Just 34.5
        lookupFor m3CrownedTables (inUnit 1 bareGas) `shouldBe` Just 43.1

    it "leaves a flow named without its unit on a crowned row it can convert from" $ do
        lookupFor perUnitTables (inUnit 1 bareGas) `shouldBe` Just 43.1
        lookupFor m3CrownedTables (inUnit 2 bareGas) `shouldBe` Just 34.5
        -- A bare line in the flow's own unit keeps serving it, though a /m3
        -- line says otherwise.
        let bareLine =
                tablesOf
                    [ (mkCF 1 "Gas, natural" "m3" 40.0, Just (Resolution (mkFlow 1 "Gas, natural") ByUUID))
                    , (mkCF 20 "Gas, natural/m3" "m3" 34.5, Nothing)
                    ]
        lookupFor bareLine (inUnit 2 bareGas) `shouldBe` Just 40.0

    it "reads the unit through the unit table, whatever its spelling" $
        lookupFor perUnitTables (inUnit 3 bareGas) `shouldBe` Just 34.5

    it "reads the row at the place the flow reads, its subcompartment or the whole medium" $
        lookupFor perUnitTables (inUnit 2 (mkFlowAt 7 "Gas, natural, in ground" (Just "in ground"))) `shouldBe` Just 34.5

    it "never guesses between two rows of the flow's dimension that disagree" $ do
        let twoVolumes =
                tablesOf
                    [ (mkCF 1 "Gas, natural/kg" "kg" 43.1, Just (Resolution kgFlow ByUUID))
                    , (mkCF 20 "Gas, natural/m3" "m3" 34.5, Nothing)
                    , (mkCF 21 "Gas, natural/Sm3" "Sm3" 36.0, Nothing)
                    ]
        -- The rung says it refused, and the cascade goes on to the crowned /kg row, as before.
        let flow = inUnit 2 bareGas
        isAmbiguous (lookup RungUnitVariant (cascadeTrail units twoVolumes (M.singleton (bfId flow) flow) (bfId flow))) `shouldBe` True
        lookupFor twoVolumes flow `shouldBe` Just 43.1

    it "leaves the method's two per-unit rows alone when they give the flow one factor" $ do
        let sameFactor =
                tablesOf
                    [ (mkCF 1 "Gas, natural/kg" "kg" 43.1, Just (Resolution kgFlow ByUUID))
                    , (mkCF 20 "Gas, natural/m3" "m3" 34.5, Nothing)
                    , (mkCF 21 "Gas, natural/Sm3" "Sm3" 34.5, Nothing)
                    ]
        lookupFor sameFactor (inUnit 2 bareGas) `shouldBe` Just 34.5

    it "keeps the base-row ride for a variant the method has no row for" $ do
        -- Method knows only the base substance: a suffixed flow still borrows
        -- its CF through the suffix-stripping collapse (the reason the strip
        -- exists) – the variant table must not get in the way.
        let baseOnly =
                buildMethodTables
                    mempty
                    defaultUnitConfig
                    M.empty
                    [(mkCF 1 "Gas, natural" "m3" 40.0, Just (Resolution (mkFlow 1 "Gas, natural") ByUUID))]
        lookupFor baseOnly (mkFlow 4 "Gas, natural/Sm3") `shouldBe` Just 40.0

    it "refuses a variant name whose own rows disagree (true duplicate, never guesses)" $ do
        let dup =
                buildMethodTables
                    mempty
                    defaultUnitConfig
                    M.empty
                    [ (mkCF 1 "Gas, natural/kg" "kg" 10.0, Just (Resolution kgFlow ByUUID))
                    , (mkCF 2 "Gas, natural/kg" "kg" 20.0, Nothing)
                    ]
        -- The variant rung refuses; the collapsed key still answers with its
        -- winner, exactly as before this table existed. The probe flow's UUID
        -- matches no row, so the answer comes from the name cascade, not
        -- 'mtUuidCF'.
        lookupFor dup (mkFlow 99 "Gas, natural/kg") `shouldBe` Just 10.0

    it "outranks a sub-exact row keyed by the collapsed name" $ do
        -- The precedence this rung buys, and its price. The method writes the
        -- /m3 factor at no particular subcompartment and a DIFFERENT factor for
        -- the bare name at "in water"; the flow is /m3 emitted in water, so the
        -- two rows key apart and 'agreedValue' never sees the disagreement.
        -- Before this table the sub-exact row answered – right subcompartment,
        -- wrong unit, hence 0 after conversion. The unit-matched row wins now:
        -- a factor that scores beats one that cannot.
        let subExact =
                buildMethodTables
                    mempty
                    defaultUnitConfig
                    M.empty
                    [ (mkCF 1 "Gas, natural/m3" "m3" 34.5, Nothing)
                    , (inSub "in water" (mkCF 2 "Gas, natural" "kg" 43.1), Nothing)
                    ]
        lookupFor subExact (mkFlowAt 5 "Gas, natural/m3" (Just "in water")) `shouldBe` Just 34.5

    it "reaches the sea with the line for the whole medium" $ do
        let silent =
                buildMethodTables
                    mempty
                    defaultUnitConfig
                    M.empty
                    [(mkCF 1 "Water/m3" "m3" 42.95, Nothing)]
        lookupFor silent (mkFlowAt 6 "Water/m3" (Just "ocean")) `shouldBe` Just 42.95
