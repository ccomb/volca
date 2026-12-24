{-# LANGUAGE OverloadedStrings #-}

{- | The graph of a process: each link goes from a supplier to its buyer and
carries the product bought. In the sample database B buys C, and C buys D.
-}
module ActivityGraphSpec (spec) where

import Data.List (sort)
import qualified Data.Map as M
import Data.Text (Text)
import Test.Hspec

import API.Routes (getActivityGraph)
import API.Types (GraphEdge (..), GraphExport (..), GraphNode (..))
import FlowContributionSpec (runOk)

spec :: Spec
spec = describe "the graph of a process" $
    it "names on each link the product its supplier sells, in its unit" $ do
        graph <- runOk (getActivityGraph "sample" "bb000002-0000-0000-0000-000000000000" (Just 0))
        let labels = M.fromList [(gnNodeId node, gnLabel node) | node <- geNodes graph]
            link edge = (M.lookup (geSource edge) labels, M.lookup (geTarget edge) labels, geValue edge, geUnit edge, geFlowName edge)
            from supplier buyer amount product' = (Just supplier, Just buyer, amount, "kg" :: Text, product')
        sort (map link (geEdges graph))
            `shouldBe` [ from "production of product C" "production of product B" 0.4 "product C"
                       , from "production of product D" "production of product C" 0.4 "product D"
                       ]
