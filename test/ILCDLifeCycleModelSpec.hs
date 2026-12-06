{-# LANGUAGE OverloadedStrings #-}

{- | What the life cycle models of an ILCD package say, read on small databases
built by hand: which supplier they choose for a line, what they leave to the
reader and why, and the product system and scenario each model becomes.
-}
module ILCDLifeCycleModelSpec (spec) where

import qualified Data.ByteString.Char8 as BC
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.UUID as UUID
import Test.Hspec

import ILCD.LifeCycleModel
import TestHelpers (kgUnit, mkActivity, reference, techInput)
import Types

-- | The UUID ending in the number given, written in decimal digits as the sample file writes it.
uuid :: Int -> UUID
uuid n = UUID.fromWords 0 0 0 (fromIntegral (hexOf n))
  where
    hexOf :: Int -> Int
    hexOf = foldl (\acc d -> acc * 16 + d) 0 . map (\c -> fromEnum c - fromEnum '0') . show

-- Flows: two products in kilograms, the cargo a transport takes in, and a product in cubic metres.
fP, fQ, fCargo, fR, cubicMetre :: UUID
fP = uuid 101
fQ = uuid 102
fCargo = uuid 103
fR = uuid 104
cubicMetre = uuid 2

-- Processes: two makers of P, a maker of Q, a maker of R, and a consumer of P and of the cargo.
makerFR, makerDE, makerQ, makerR, consumer :: UUID
makerFR = uuid 1
makerDE = uuid 2
makerQ = uuid 3
makerR = uuid 4
consumer = uuid 5

activities :: ActivityMap
activities =
    M.fromList
        [ ((makerFR, fP), mkActivity "maker FR" [reference fP])
        , ((makerDE, fP), (mkActivity "maker DE" [reference fP]){activityLocation = "DE"})
        , ((makerQ, fQ), mkActivity "maker Q" [reference fQ])
        , ((makerR, fR), mkActivity "maker R" [(reference fR){techUnitId = cubicMetre}])
        , ((consumer, fP), consumerActivity [(techInput fP 2){techLocation = ""}, (techInput fCargo 3){techLocation = ""}])
        ]

-- The consumer, its reference line following @weight@, with a parameter computed from it.
consumerActivity :: [Exchange] -> Activity
consumerActivity inputs =
    (mkActivity "consumer" (withFormula (Just (ExchangeFormula Nothing "weight * 1")) (reference (uuid 105)) : inputs))
        { activityParameters =
            M.fromList
                [ ("weight", Parameter (InputParameter 1 Nothing) Nothing "")
                , ("double", Parameter (CalculatedParameter "weight * 2" (Just 2)) Nothing "")
                ]
        }

makes :: ProcessRef -> Bool
makes (ProcessRef a f) = maybe False (any (\ex -> exchangeIsReference ex && exchangeFlowId ex == f) . exchanges) (M.lookup (a, f) activities)

unitOf :: Bool -> UUID -> Maybe UUID
unitOf _ f
    | f == fR = Just cubicMetre
    | f `elem` [fP, fQ, fCargo] = Just kgUnit
    | otherwise = Nothing

-- | A model of two instances: the first, of the process given, feeding the second, the consumer.
feeding :: UUID -> UUID -> UUID -> Maybe T.Text -> ModelRaw
feeding upstream out input location =
    ModelRaw
        { mrName = "model"
        , mrReference = Just 1
        , mrInstances =
            M.fromList
                [ (0, InstanceRaw (Just upstream) (Just 1) [] [(out, [Downstream 1 input location])])
                , (1, InstanceRaw (Just consumer) (Just 1) [] [])
                ]
        , mrUnread = []
        }

choices :: [ModelRaw] -> M.Map LineKey ProcessRef
choices models = cnChoices (connected models)

connected :: [ModelRaw] -> Connected
connected models = firstChoices makes unitOf activities (M.fromList (zip (map uuid [900 ..]) models))

spec :: Spec
spec = do
    describe "the connections of a life cycle model" $ do
        it "choose the supplier they name, ahead of the ranking" $
            choices [feeding makerDE fP fP Nothing] `shouldBe` M.singleton (LineKey consumer fP "") (ProcessRef makerDE fP)

        it "link an input of another flow in the same unit, under the flow the supplier makes" $
            choices [feeding makerQ fQ fCargo Nothing] `shouldBe` M.singleton (LineKey consumer fCargo "") (ProcessRef makerQ fQ)

        it "leave an input of another unit to the reader, and say why" $ do
            choices [feeding makerR fR fCargo Nothing] `shouldBe` M.empty
            cnNotes (connected [feeding makerR fR fCargo Nothing]) `shouldSatisfy` any ("different units" `T.isInfixOf`)

        it "leave a line two models disagree on to the ranking, count it, and name both models" $ do
            let models = [feeding makerFR fP fP Nothing, (feeding makerDE fP fP Nothing){mrName = "other"}]
            choices models `shouldBe` M.empty
            cnDisputed (connected models) `shouldBe` 1
            cnNotes (connected models) `shouldSatisfy` any (\n -> "model" `T.isInfixOf` n && "other" `T.isInfixOf` n)

        it "agree with themselves when two models name the same supplier" $
            choices [feeding makerDE fP fP Nothing, (feeding makerDE fP fP Nothing){mrName = "other"}] `shouldBe` M.singleton (LineKey consumer fP "") (ProcessRef makerDE fP)

        it "link the one input of the flow when the location they state is on no line" $
            choices [feeding makerDE fP fP (Just "GLO")] `shouldBe` M.singleton (LineKey consumer fP "") (ProcessRef makerDE fP)

        it "link only the inputs at the location they state when a line has it" $ do
            let twoPlaces = M.insert (consumer, fP) (consumerActivity [(techInput fP 1){techLocation = "FR"}, (techInput fP 1){techLocation = "DE"}]) activities
                stated = cnChoices (firstChoices makes unitOf twoPlaces (M.singleton (uuid 900) (feeding makerDE fP fP (Just "DE"))))
            stated `shouldBe` M.singleton (LineKey consumer fP "DE") (ProcessRef makerDE fP)

        it "link no input, and say why, when the flow is taken in at several locations and they state none" $ do
            let twoPlaces = M.insert (consumer, fP) (consumerActivity [(techInput fP 1){techLocation = "FR"}, (techInput fP 1){techLocation = "DE"}]) activities
                unstated = firstChoices makes unitOf twoPlaces (M.singleton (uuid 900) (feeding makerDE fP fP Nothing))
            cnChoices unstated `shouldBe` M.empty
            cnNotes unstated `shouldSatisfy` any ("several locations" `T.isInfixOf`)

        it "leave a connection out when the upstream process does not make the flow it leaves by" $ do
            choices [feeding makerFR fQ fP Nothing] `shouldBe` M.empty
            cnNotes (connected [feeding makerFR fQ fP Nothing]) `shouldSatisfy` any ("not its reference product" `T.isInfixOf`)

        it "leave a connection out when it names an instance the model does not hold" $ do
            let lost = feeding makerDE fP fP Nothing
                model = lost{mrInstances = M.adjust (\i -> i{irOutputs = [(fP, [Downstream 7 fP Nothing])]}) 0 (mrInstances lost)}
            choices [model] `shouldBe` M.empty
            cnNotes (connected [model]) `shouldSatisfy` any ("instance the model does not hold" `T.isInfixOf`)

        it "give the chosen supplier to the line it was made for, and to no other" $ do
            let made = choices [feeding makerDE fP fP Nothing]
            M.lookup (lineKeyOf consumer ((techInput fP 2){techLocation = ""})) made `shouldBe` Just (ProcessRef makerDE fP)
            M.lookup (lineKeyOf consumer ((techInput fP 2){techLocation = "FR"})) made `shouldBe` Nothing
            M.lookup (lineKeyOf makerFR ((techInput fP 2){techLocation = ""})) made `shouldBe` Nothing

    describe "a life cycle model as a product system" $ do
        let systemOf model = productSystems activities M.empty (M.singleton (uuid 900) model)
            withValues values = (feeding makerDE fP fP Nothing){mrInstances = M.insert 1 (InstanceRaw (Just consumer) (Just 5) values []) (mrInstances (feeding makerDE fP fP Nothing))}

        it "makes the reference line as written at the model's values, times its factor" $
            map systemTarget (fst (systemOf (withValues [("weight", 0.2)]))) `shouldBe` [1.0]

        it "keeps the values of its instances as one scenario, under the process's spelling" $
            map systemSets (fst (systemOf (withValues [("WEIGHT", 0.2)]))) `shouldBe` [[ParameterSet "values of the model" [Redefinition "weight" 0.2 (OfProcess consumer)]]]

        it "keeps no scenario when one instance states a value and another of the same process takes the default" $ do
            let model = (withValues [("weight", 2)]){mrInstances = M.insert 2 (InstanceRaw (Just consumer) (Just 1) [] []) (mrInstances (withValues [("weight", 2)]))}
                (systems, notes) = systemOf model
            map systemSets systems `shouldBe` [[]]
            notes `shouldSatisfy` any ("different values" `T.isInfixOf`)

        it "keeps one value when two instances give it under two spellings" $ do
            let model = (withValues [("weight", 2)]){mrInstances = M.insert 2 (InstanceRaw (Just consumer) (Just 1) [("Weight", 2)] []) (mrInstances (withValues [("weight", 2)]))}
            map systemSets (fst (systemOf model)) `shouldBe` [[ParameterSet "values of the model" [Redefinition "weight" 2 (OfProcess consumer)]]]

        it "leaves out a value of a computed parameter or of one the process does not have, and keeps the others" $ do
            let (systems, notes) = systemOf (withValues [("weight", 0.2), ("double", 9), ("absent", 1)])
            map systemSets systems `shouldBe` [[ParameterSet "values of the model" [Redefinition "weight" 0.2 (OfProcess consumer)]]]
            notes `shouldSatisfy` any ("computed by a formula" `T.isInfixOf`)
            notes `shouldSatisfy` any ("not a parameter" `T.isInfixOf`)

        it "finds a value under the name the process's parameter was read as" $ do
            let renamedActivities = M.adjust (\a -> a{activityParameters = M.insert "loadfactor" (Parameter (InputParameter 1 Nothing) Nothing "") (activityParameters a)}) (consumer, fP) activities
                (systems, _) = productSystems renamedActivities (M.singleton consumer (M.singleton "load-factor" "loadfactor")) (M.singleton (uuid 900) (withValues [("load-factor", 0.8)]))
            map systemSets systems `shouldBe` [[ParameterSet "values of the model" [Redefinition "loadfactor" 0.8 (OfProcess consumer)]]]

        it "names no reference, and says why, when its reference instance gives one parameter two values" $ do
            let (systems, notes) = systemOf (withValues [("weight", 0.2), ("Weight", 0.5)])
            map systemReference systems `shouldBe` [Nothing]
            notes `shouldSatisfy` any ("two values" `T.isInfixOf`)

        it "names no reference, and says why, when its reference instance states no factor" $ do
            let model = (withValues []){mrInstances = M.adjust (\i -> i{irFactor = Nothing}) 1 (mrInstances (withValues []))}
                (systems, notes) = systemOf model
            map systemReference systems `shouldBe` [Nothing]
            notes `shouldSatisfy` any ("multiplication factor" `T.isInfixOf`)

        it "names apart two models of one name, so that both scenarios are kept" $ do
            let model = withValues [("weight", 0.2)]
                (systems, _) = productSystems activities M.empty (M.fromList [(uuid 900, model), (uuid 901, model)])
            length (M.fromList [(systemName s, ()) | s <- systems]) `shouldBe` 2

    describe "a life cycle model file" $ do
        it "is read with its instances, factors, parameters and connections" $
            fmap snd (parseModelXML sample)
                `shouldBe` Just
                    ( Right
                        ModelRaw
                            { mrName = "a part"
                            , mrReference = Just 1
                            , mrInstances =
                                M.fromList
                                    [ (0, InstanceRaw (Just makerDE) (Just 1.02) [] [(fP, [Downstream 1 fCargo (Just "GLO")])])
                                    , (1, InstanceRaw (Just consumer) (Just 4.000000000000001e-6) [("distance", 200), ("utilisation", 0.6)] [])
                                    ]
                            , mrUnread = []
                            }
                    )

        it "says what it cannot read, such as a parameter value that is not a number" $
            fmap (fmap mrUnread . snd) (parseModelXML (BC.pack (T.unpack (T.replace ">0.6<" ">0,6<" (T.pack (BC.unpack sample))))))
                `shouldBe` Just (Right ["parameter utilisation: 0,6 is not a number"])

        it "is refused when two instances share an internal id" $
            fmap (either (const "refused") (const "read") . snd) (parseModelXML (BC.pack (T.unpack (T.replace "dataSetInternalID=\"1\"" "dataSetInternalID=\"0\"" (T.pack (BC.unpack sample)))))) `shouldBe` Just ("refused" :: String)

sample :: BC.ByteString
sample =
    BC.pack $
        unlines
            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
            , "<lifeCycleModelDataSet xmlns=\"http://eplca.jrc.ec.europa.eu/ILCD/LifeCycleModel/2017\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\" version=\"1.1\">"
            , "  <lifeCycleModelInformation>"
            , "    <dataSetInformation>"
            , "      <common:UUID>00000000-0000-0000-0000-000000000900</common:UUID>"
            , "      <name><baseName xml:lang=\"en\">a part</baseName></name>"
            , "    </dataSetInformation>"
            , "    <quantitativeReference><referenceToReferenceProcess>1</referenceToReferenceProcess></quantitativeReference>"
            , "    <technology><processes>"
            , "      <processInstance dataSetInternalID=\"0\" multiplicationFactor=\"1.02\">"
            , "        <referenceToProcess refObjectId=\"00000000-0000-0000-0000-000000000002\" type=\"process data set\" version=\"01.00.000\">"
            , "          <common:shortDescription xml:lang=\"en\">maker DE</common:shortDescription>"
            , "        </referenceToProcess>"
            , "        <connections>"
            , "          <outputExchange dominant=\"true\" flowUUID=\"00000000-0000-0000-0000-000000000101\">"
            , "            <downstreamProcess flowUUID=\"00000000-0000-0000-0000-000000000103\" id=\"1\" location=\"GLO\"/>"
            , "          </outputExchange>"
            , "        </connections>"
            , "      </processInstance>"
            , "      <processInstance dataSetInternalID=\"1\" multiplicationFactor=\"4.000000000000001E-6\">"
            , "        <referenceToProcess refObjectId=\"00000000-0000-0000-0000-000000000005\" type=\"process data set\" version=\"01.00.000\"/>"
            , "        <parameters><parameter name=\"distance\">200</parameter><parameter name=\"utilisation\">0.6</parameter></parameters>"
            , "      </processInstance>"
            , "    </processes></technology>"
            , "  </lifeCycleModelInformation>"
            , "</lifeCycleModelDataSet>"
            ]
