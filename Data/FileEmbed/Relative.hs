

-- | Convenience wrappers functions in 'Data.FileEmbed' that convert file paths to to paths relative to the package root.
-- 
-- When building with Stack, the build will always be executed with a current working directory of the root of the package 
-- (where your .cabal file is located). However, if you load up multiple packages with @stack ghci@, 
-- the working directory may be something else entirely.
--
-- This means for example, the @Data.FileEmbed.embed*@ functions may break in a HLS session (as this uses GHCi under the hood)
-- resulting in spurious error messages and red lines in one's editor for code in will happy build in @stack build@.
--
-- Using these functions instead of those in 'Data.FileEmbed' will ensure that the file paths are always 
-- resolved relative to the package root regardless of the current working directory.
--
-- Note in this library, we don't use 'Data.FileEmbed.makeRelativeToProject' but instead use 'Language.Haskell.TH.Syntax.makeRelativeToProject'.
--
-- 'Data.FileEmbed.makeRelativeToProject' achieves it's goal by searching down directories for a @*.cabal@ file,
-- whereas 'Language.Haskell.TH.Syntax.makeRelativeToProject' ends up just calling 'GHC.Internal.TH.Syntax.qGetPackageRoot', 
-- which is an inbuilt Template Haskell function. Presumably it's faster.
--
-- One may consider replacing the implementation in 'Data.FileEmbed.makeRelativeToProject' with 
-- 'Language.Haskell.TH.Syntax.makeRelativeToProject', but perhaps 'Language.Haskell.TH.Syntax.makeRelativeToProject'
-- has been added recently and we'll want to CPP guard it for older versions of GHC that don't have it.
module Data.FileEmbed.Relative
( embedFile
, embedFileIfExists
, embedOneFileOf
, embedDir
, embedDirListing
, embedStringFile
, embedOneStringFileOf
, getDir
) where

import qualified Data.FileEmbed as FileEmbed
import qualified Data.ByteString as B
import Control.Monad ((>=>))
import Language.Haskell.TH (Q, Exp, runIO)
-- Note: I believe 'makeRelativeToProject' should be really called @makeRelativeToPackage@, as it searches for a @*.cabal@ file, 
-- which is a package description file, not a @cabal.project@ file or @stack.yaml@ file, which are project description files.
--
-- If you actually look at the implementation of 'Language.Haskell.TH.Syntax.makeRelativeToProject':
-- https://hackage-content.haskell.org/package/template-haskell-2.24.0.0/docs/src/Language.Haskell.TH.Syntax.html#makeRelativeToProject
-- it actually just calls 'getPackageRoot' (not getProjectRoot), which suggests to me that the weird naming 
-- of this function is a historical accident 
import Language.Haskell.TH.Syntax (makeRelativeToProject)

-- | Embed a single file in your source code.
--
-- > import qualified Data.ByteString
-- >
-- > myFile :: Data.ByteString.ByteString
-- > myFile = $(embedFile "dirName/fileName")
embedFile :: FilePath -> Q Exp
embedFile = makeRelativeToProject >=> FileEmbed.embedFile

-- | Maybe embed a single file in your source code depending on whether or not file exists.
--
-- Warning: When a build is compiled with the file missing, a recompile when the
-- file exists might not trigger an embed of the file. You might try to fix this
-- by doing a clean build or using GHC's -fforce-recomp flag.
--
-- > import qualified Data.ByteString
-- >
-- > maybeMyFile :: Maybe Data.ByteString.ByteString
-- > maybeMyFile = $(embedFileIfExists "dirName/fileName")
embedFileIfExists :: FilePath -> Q Exp
embedFileIfExists = makeRelativeToProject >=> FileEmbed.embedFileIfExists

-- | Embed a single existing file in your source code
-- out of list a list of paths supplied.
--
-- Warning: When a build is compiled with initial file(s) in the list missing, a
-- recompile when one of those files exists might not trigger an embed of the
-- first such file. You might try to fix this by doing a clean build or using
-- GHC's -fforce-recomp flag.
--
-- > import qualified Data.ByteString
-- >
-- > myFile :: Data.ByteString.ByteString
-- > myFile = $(embedOneFileOf [ "dirName/fileName", "src/dirName/fileName" ])
embedOneFileOf :: [FilePath] -> Q Exp
embedOneFileOf = mapM makeRelativeToProject >=> FileEmbed.embedOneFileOf

-- | Embed a directory recursively in your source code.
--
-- Warning: When a build is compiled with a file missing from the directory, a
-- recompile when that file is added might not trigger an embed of the file. You
-- might try to fix this by doing a clean build or using GHC's -fforce-recomp
-- flag.
--
-- > import qualified Data.ByteString
-- >
-- > myDir :: [(FilePath, Data.ByteString.ByteString)]
-- > myDir = $(embedDir "dirName")
embedDir :: FilePath -> Q Exp
embedDir = makeRelativeToProject >=> FileEmbed.embedDir

-- | Embed a directory listing recursively in your source code.
--
-- > myFiles :: [FilePath]
-- > myFiles = $(embedDirListing "dirName")
embedDirListing :: FilePath -> Q Exp
embedDirListing = makeRelativeToProject >=> FileEmbed.embedDirListing

-- | Embed a single file in your source code.
--
-- > import Data.String
-- >
-- > myFile :: IsString a => a
-- > myFile = $(embedStringFile "dirName/fileName")
embedStringFile :: FilePath -> Q Exp
embedStringFile = makeRelativeToProject >=> FileEmbed.embedStringFile

-- | Embed a single existing string file in your source code
-- out of list a list of paths supplied.
--
-- Warning: When a build is compiled with initial file(s) in the list missing, a
-- recompile when one of those files exists might not trigger an embed of the
-- first such file. You might try to fix this by doing a clean build or using
-- GHC's -fforce-recomp flag.
embedOneStringFileOf :: [FilePath] -> Q Exp
embedOneStringFileOf = mapM makeRelativeToProject >=> FileEmbed.embedOneStringFileOf

-- | Get a directory tree in the IO monad.
--
-- Note, unlike 'Data.FileEmbed.getDir', this function does not run in the IO monad, 
-- but instead runs in the Template Haskell Q monad, so you can't use this at runtime.
-- This is because 'Language.Haskell.TH.Syntax.makeRelativeToProject' is a Template Haskell function.
getDir :: FilePath -> Q [(FilePath, B.ByteString)]
getDir = makeRelativeToProject >=> runIO . FileEmbed.getDir
