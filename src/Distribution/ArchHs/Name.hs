{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}

-- | Copyright: (c) 2020-2021 berberman
-- SPDX-License-Identifier: MIT
-- Maintainer: berberman <berberman@yandex.com>
-- Stability: experimental
-- Portability: portable
--
-- Naming conversion between haskell package in hackage and archlinux extra repo.
--
-- To distribute a haskell package to archlinux, the name of package should be changed according to the naming convention:
--
--   (1) for haskell libraries, their names must have @haskell-@ prefix
--
--   (2) for programs, it depends on circumstances
--
--   (3) names should always be in lower case
--
-- However, it's not enough to prefix the string with @haskell-@ and trasform to lower case; in some special situations, the hackage name
-- may have @haskell-@ prefix already, or the case is irregular, thus we have to a name preset, @NAME_PRESET.json@, manually.
-- Once a package distributed to archlinux, whose name conform to above-mentioned situation, the name preset should be upgraded correspondingly.
--
-- At runtime, @NAME_PRESET.json@ is loaded from GitHub Raw and falls back to the copy embedded during compilation when fetching or parsing fails.
--
-- Converting a archlinux extra name to hackage name following these steps:
--
--   (1) Find if the name preset contains this rule
--   (2) If it contains, then use it; or remove the @haskell-@ prefix
--
-- Converting a hackage name to archlinux extra name following these steps:
--
--   (1) Find if the name preset contains this rule
--   (2) If it contains, then use it; or add the @haskell-@ prefix
--
-- For details, see the type 'MyName' and type class 'HasMyName' with its instances.
module Distribution.ArchHs.Name
  ( MyName,
    NameRep (..),
    HasMyName (..),
    toArchLinuxName,
    toHackageName,
    resolvePackageName,
    isHaskellPackage,
    isGHCLibs,
    ghcProvidedPackages,
  )
where

import Data.Char (toLower)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.String (IsString, fromString)
import Distribution.ArchHs.Internal.NamePresetLoader
  ( NamePreset,
    isPresetExtra,
    loadNamePreset,
    lookupExtraToHackage,
    lookupHackageToExtra,
    mkNamePreset,
  )
import Distribution.ArchHs.Internal.NamePresetTH (loadEmbeddedPreset)
import Distribution.ArchHs.Internal.Prelude
import Distribution.ArchHs.Local
import Distribution.ArchHs.Types
import System.IO.Unsafe (unsafePerformIO)

-- | The representation of a package name.
data NameRep
  = -- |  archlinx extra style
    ArchLinuxRep
  | -- | hackage style
    HackageRep

embeddedNamePresetP :: NamePreset
embeddedNamePresetP = mkNamePreset . Map.fromList $ $(loadEmbeddedPreset)

{-# NOINLINE namePresetP #-}
namePresetP :: NamePreset
namePresetP = unsafePerformIO $ loadNamePreset embeddedNamePresetP

-- | Convert a name from extra representation to hackage representation, according to the name preset.
-- If the preset doesn't contain this mapping rule, the function will return 'Nothing'.
extraToHackageP :: MyName 'ArchLinuxRep -> Maybe (MyName 'HackageRep)
extraToHackageP (MyName name) = MyName <$> lookupExtraToHackage namePresetP name

-- | Convert a name from hackage representation to archlinux extra representation, according to the name preset.
-- If the preset doesn't contain this mapping rule, the function will return 'Nothing'.
hackageToExtraP :: MyName 'HackageRep -> Maybe (MyName 'ArchLinuxRep)
hackageToExtraP (MyName name) = MyName <$> lookupHackageToExtra namePresetP name

-- | A general package name representation.
-- It has a phantom @a@, which indexes this name.
-- Normally, the index should be the data kinds of 'NameRep'.
--
-- In Cabal API, packages' names are represented by the type 'PackageName';
-- in arch-hs, names parsed from @extra.db@ are represented by the type 'ArchLinuxName'.
-- It would be tedious to use two converting functions everywhere, so here comes a intermediate data type
-- to unify them, with type level constraints as bonus.
newtype MyName a = MyName
  { -- | Unwrap the value.
    unsafeUnMyName :: String
  }
  deriving stock (Show, Read, Eq, Ord, Generic)
  deriving anyclass (NFData)

instance IsString (MyName a) where
  fromString = MyName

-- | 'HasMyName' indicates that the type @a@ can be converted to 'MyName'.
-- This is where the actually conversion occurs.
class HasMyName a where
  -- | To 'MyName' in hackage style.
  toHackageRep :: a -> MyName 'HackageRep

  -- | To 'MyName' in extra style.
  toArchLinuxRep :: a -> MyName 'ArchLinuxRep

instance HasMyName (MyName 'ArchLinuxRep) where
  toHackageRep = toHackageRep . ArchLinuxName . unsafeUnMyName
  toArchLinuxRep = id

instance HasMyName (MyName 'HackageRep) where
  toHackageRep = id
  toArchLinuxRep = toArchLinuxRep . mkPackageName . unsafeUnMyName

instance HasMyName PackageName where
  toHackageRep = MyName . unPackageName
  toArchLinuxRep = go . unPackageName
    where
      go s = case hackageToExtraP (MyName s) of
        Just x -> x
        _ ->
          MyName . fmap toLower $
            ( if "haskell-" `isPrefixOf` s
                then s
                else "haskell-" <> s
            )

instance HasMyName ArchLinuxName where
  toHackageRep = go . unArchLinuxName
    where
      go s = case extraToHackageP (MyName s) of
        Just x -> x
        _ -> MyName $ drop 8 s
  toArchLinuxRep = MyName . unArchLinuxName

-- | Back to 'ArchLinuxName'.
mToArchLinuxName :: MyName 'ArchLinuxRep -> ArchLinuxName
mToArchLinuxName = ArchLinuxName . unsafeUnMyName

-- | Back to 'PackageName'.
mToHackageName :: MyName 'HackageRep -> PackageName
mToHackageName = mkPackageName . unsafeUnMyName

-- | Convert @n@ to 'ArchLinuxName'.
toArchLinuxName :: HasMyName n => n -> ArchLinuxName
toArchLinuxName = mToArchLinuxName . toArchLinuxRep

-- | Convert @n@ to 'PackageName'.
toHackageName :: HasMyName n => n -> PackageName
toHackageName = mToHackageName . toHackageRep

-- | Accept either a Hackage name or an Arch package name from user input.
-- The preset preserves names such as @haskell-src-exts@ and restores Hackage
-- capitalization before the usual @haskell-@ prefix is removed.
resolvePackageName :: String -> PackageName
resolvePackageName name
  | isHaskellPackage archName = toHackageName archName
  | otherwise = mkPackageName name
  where
    archName = ArchLinuxName name

-- | Check if a package in archlinux extra repo is haskell package.
--
-- i.e. it is in @preset@ or has @haskell-@ prefix.
-- Attention: There is no guarantee that the package exists in hackage.
isHaskellPackage :: ArchLinuxName -> Bool
isHaskellPackage (toArchLinuxRep -> rep) =
  isPresetExtra namePresetP name || "haskell-" `isPrefixOf` name
  where
    name = unsafeUnMyName rep

-- | Check if a package is GHC or GHC Libs

--- >>> isGHCLibs "ghc"
-- True
--- >>> isGHCLibs "text"
-- True
--- >>> isGHCLibs "arch-hs"
-- False
isGHCLibs :: PackageName -> Bool
isGHCLibs name = name == "ghc" || name `elem` ghcLibList

ghcProvidedPackages :: ExtraDB -> Set.Set PackageName
ghcProvidedPackages extra =
  Set.fromList $
    mkPackageName "ghc" : ghcLibList
      <> [ toHackageName name
           | provider <- ["ghc", "ghc-libs"],
             Just desc <- [Map.lookup (ArchLinuxName provider) extra],
             PkgDependent name _ <- _provides desc,
             isHaskellPackage name
         ]
