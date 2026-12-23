{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

-- | Compile-time-only helpers. Keep this module independent of runtime modules
-- that reach the ALPM FFI, since Template Haskell loads it without package C
-- objects during compilation.
module Distribution.ArchHs.Internal.NamePresetTH (loadEmbeddedPreset) where

import Data.Aeson (decodeStrict)
import qualified Data.ByteString as BS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (addDependentFile)
import System.Directory (getCurrentDirectory)
import System.FilePath ((</>))

loadEmbeddedPreset :: Q Exp
loadEmbeddedPreset = do
  path <- runIO $ (</> "data" </> "NAME_PRESET.json") <$> getCurrentDirectory
  addDependentFile path
  txt <- runIO $ BS.readFile path
  let preset = case decodeStrict @(Map String String) txt of
        Just x | not $ Map.null x -> x
        _ -> error "Failed to parse json"
  listE
    [ [|($(litE $ stringL from), $(litE $ stringL to))|]
      | (from, to) <- Map.toList preset
    ]
