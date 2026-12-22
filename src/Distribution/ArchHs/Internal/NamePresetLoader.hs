{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

module Distribution.ArchHs.Internal.NamePresetLoader
  ( NamePreset,
    mkNamePreset,
    loadEmbeddedPreset,
    loadNamePreset,
    lookupExtraToHackage,
    lookupHackageToExtra,
    isPresetExtra,
  )
where

import qualified Control.Exception as Exception
import Data.Aeson (decodeStrict)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Tuple (swap)
import Distribution.ArchHs.PP (pretty, printInfo, printWarn, (<+>))
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (addDependentFile)
import Network.HTTP.Client (HttpException, Response, httpLbs, newManager, parseRequest, responseBody, responseStatus)
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Status (statusCode)
import System.Directory (getCurrentDirectory)
import System.FilePath ((</>))

data NamePreset = NamePreset
  { extraToHackageMap :: Map String String,
    hackageToExtraMap :: Map String String
  }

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

mkNamePreset :: Map String String -> NamePreset
mkNamePreset mappings =
  NamePreset
    { extraToHackageMap = mappings,
      hackageToExtraMap = Map.fromList . fmap swap . Map.toList $ mappings
    }

loadNamePreset :: NamePreset -> IO NamePreset
loadNamePreset fallback = do
  printInfo $ "Loading name preset from" <+> pretty presetUrl
  fetched <- Exception.try @HttpException $ do
    manager <- newManager tlsManagerSettings
    request <- parseRequest presetUrl
    httpLbs request manager
  case fetched of
    Right response ->
      case responseNamePreset response of
        Just preset -> pure preset
        Nothing -> do
          printWarn "Invalid name preset from GitHub Raw, using the embedded preset"
          pure fallback
    Left (_ :: HttpException) -> do
      printWarn "Unable to fetch name preset from GitHub Raw, using the embedded preset"
      pure fallback

presetUrl :: String
presetUrl = "https://raw.githubusercontent.com/berberman/arch-hs/master/data/NAME_PRESET.json"

responseNamePreset :: Response LBS.ByteString -> Maybe NamePreset
responseNamePreset response
  | statusCode (responseStatus response) /= 200 = Nothing
  | otherwise =
      case decodeStrict @(Map String String) $ LBS.toStrict $ responseBody response of
        Just mappings | not $ Map.null mappings -> Just $ mkNamePreset mappings
        _ -> Nothing

lookupExtraToHackage :: NamePreset -> String -> Maybe String
lookupExtraToHackage preset name = Map.lookup name $ extraToHackageMap preset

lookupHackageToExtra :: NamePreset -> String -> Maybe String
lookupHackageToExtra preset name = Map.lookup name $ hackageToExtraMap preset

isPresetExtra :: NamePreset -> String -> Bool
isPresetExtra preset name = Map.member name $ extraToHackageMap preset
