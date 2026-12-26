{-# LANGUAGE OverloadedStrings #-}

{- | The reference tables and the method collections the binary carries, read
from @data/@ at build time by gen-version.sh. A configuration refers to one by
its name: to replace it with a file of its own, or to switch it off. The four
list tables have a name because a TOML array entry names them; the geographies
are a single top-level key and have none.
-}
module Builtin (
    BuiltinTable (..),
    builtinTables,
    builtinName,
    builtinContent,
    builtinGeographies,
    builtinChemSynonyms,
    builtinSimaProSubcompartments,
    builtinOpenLcaUnits,
    BuiltinMethod (..),
    builtinMethods,
    builtinMethodName,
    builtinMethodDescription,
    builtinMethodContent,
    builtinMethodCatalog,
    builtinGroupSets,
    BuiltinLabel (..),
    builtinLabels,
    builtinLabelName,
    builtinLabelContent,
    DataVersion (..),
    builtinDataVersion,
) where

import qualified Builtin.Literals as L
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T

data BuiltinTable = BuiltinFlowSynonyms | BuiltinCompartments | BuiltinUnits | BuiltinEnergyDensities
    deriving (Eq, Ord, Show, Enum, Bounded)

builtinTables :: [BuiltinTable]
builtinTables = [minBound .. maxBound]

-- | The name a configuration uses to refer to the table.
builtinName :: BuiltinTable -> Text
builtinName BuiltinFlowSynonyms = "Default flow synonyms"
builtinName BuiltinCompartments = "Default compartment mapping"
builtinName BuiltinUnits = "Default units"
builtinName BuiltinEnergyDensities = "Default energy densities"

{- | Lenient because the literal is base64 the generator wrote from a file;
'BuiltinSpec' compares the result with that file, so a mangled literal fails
a test rather than a startup.
-}
builtinContent :: BuiltinTable -> BL.ByteString
builtinContent = decode . literal
  where
    literal :: BuiltinTable -> String
    literal BuiltinFlowSynonyms = L.flowsCsv
    literal BuiltinCompartments = L.compartmentsCsv
    literal BuiltinUnits = L.unitsCsv
    literal BuiltinEnergyDensities = L.energyDensityCsv

builtinGeographies :: BL.ByteString
builtinGeographies = decode L.geographiesCsv

-- | The chemical names and formulas, each with its CAS, read when no @chem-synonyms@ file is configured.
builtinChemSynonyms :: BL.ByteString
builtinChemSynonyms = decode L.chemSynonymsCsv

-- | SimaPro's word for each canonical place, as @data/simapro_subcompartments.csv@ writes it.
builtinSimaProSubcompartments :: BL.ByteString
builtinSimaProSubcompartments = decode L.simaProSubcompartmentsCsv

-- | openLCA's reference unit groups, properties and units, one row per unit.
builtinOpenLcaUnits :: BL.ByteString
builtinOpenLcaUnits = decode L.openLcaUnitsCsv

-- | The method collections the binary carries, each a columnar method CSV.
data BuiltinMethod = BuiltinPlainIndicators
    deriving (Eq, Ord, Show, Enum, Bounded)

builtinMethods :: [BuiltinMethod]
builtinMethods = [minBound .. maxBound]

-- | The name a configuration uses to refer to the collection.
builtinMethodName :: BuiltinMethod -> Text
builtinMethodName BuiltinPlainIndicators = "plain-indicators"

builtinMethodDescription :: BuiltinMethod -> Text
builtinMethodDescription BuiltinPlainIndicators = "Raw physical amounts counted upstream (CF=1.0)"

builtinMethodContent :: BuiltinMethod -> BL.ByteString
builtinMethodContent BuiltinPlainIndicators = decode L.plainIndicatorsCsv

-- | The method collections an engine offers to download, as @data/method-catalog.toml@ states them.
builtinMethodCatalog :: BL.ByteString
builtinMethodCatalog = decode L.methodCatalogToml

-- | The sets of groups made ready for a classification system, as @data/group-sets.json@ writes them.
builtinGroupSets :: BL.ByteString
builtinGroupSets = decode L.groupSetsJson

-- | The labels the engine recognises, each a table of @data/labels/@ that "Database.Label" reads.
data BuiltinLabel
    = {- | Organic farming in the European Union, after Annexes I and II of
      Regulation (EU) 2021/1165 as published in July 2021. The substances it
      allows only in traps, and ethylene, which ripens stored fruit, are left out:
      in the soil they contradict the claim.
      -}
      BuiltinOrganicEu
    deriving (Eq, Ord, Show, Enum, Bounded)

builtinLabels :: [BuiltinLabel]
builtinLabels = [minBound .. maxBound]

-- | The name of the label, which is that of its file.
builtinLabelName :: BuiltinLabel -> Text
builtinLabelName BuiltinOrganicEu = "organic-eu"

builtinLabelContent :: BuiltinLabel -> BL.ByteString
builtinLabelContent BuiltinOrganicEu = decode L.organicEuCsv

decode :: String -> BL.ByteString
decode = BL.fromStrict . B64.decodeLenient . BC.pack

-- | The version of the built-in reference data, as @data/VERSION@ states it.
newtype DataVersion = DataVersion {unDataVersion :: Text}
    deriving (Show, Eq)

builtinDataVersion :: DataVersion
builtinDataVersion = DataVersion (T.pack L.dataVersion)
