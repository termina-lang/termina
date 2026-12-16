-- | The revision of a git checkout, as git describe gives it without the v of
-- the tag: 0.8.1 on the tag of a release, 0.8.1-7-g9aaefcb seven commits after
-- it, with -dirty when there are changes not committed. It tells apart two
-- builds of a branch that the version of a release shows as the same. The
-- revision of the checkout of the transpiler is fixed when it is compiled.
module Utils.GitRevision (gitRevision, gitRevisionAtCompileTime) where

import Control.Exception (IOException, try)
import Data.Char (isDigit, isSpace)
import Language.Haskell.TH (Exp, Q, runIO)
import Language.Haskell.TH.Syntax (addDependentFile, lift)
import System.Directory (doesFileExist, doesPathExist, makeAbsolute)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

-- | The revision of the git checkout in a folder, or none when the folder is
-- not a checkout, git is missing or git refuses the folder.
gitRevision :: FilePath -> IO (Maybe String)
gitRevision dir = do
    checkout <- doesPathExist (dir </> ".git")
    if not checkout then return Nothing else
        (>>= withoutV) <$> git dir ["describe", "--tags", "--always", "--dirty"]

-- | The revision of the checkout the transpiler is compiled from. The module
-- that uses it is compiled again when the commit changes; a change not
-- committed only shows as -dirty when that module is compiled again.
gitRevisionAtCompileTime :: Q Exp
gitRevisionAtCompileTime = do
    revision <- runIO (gitRevision ".")
    files <- runIO gitFiles
    mapM_ addDependentFile files
    lift revision

  where

    -- | HEAD, the ref it points to and the index, wherever the checkout keeps
    -- them, a worktree included
    gitFiles = do
        ref <- git "." ["symbolic-ref", "-q", "HEAD"]
        paths <- mapM (\p -> git "." ["rev-parse", "--git-path", p])
            (["HEAD", "index", "packed-refs"] ++ maybe [] (: []) ref)
        existing <- filterExisting [p | Just p <- paths]
        mapM makeAbsolute existing

    filterExisting = fmap concat . mapM (\p -> do
        exists <- doesFileExist p
        return [p | exists])

-- | The first line of the output of a git command run in a folder
git :: FilePath -> [String] -> IO (Maybe String)
git dir args = do
    result <- try (readProcessWithExitCode "git" (["-C", dir] ++ args) "")
    return $ case result :: Either IOException (ExitCode, String, String) of
        Right (ExitSuccess, out, _) -> case filter (not . isSpace) (takeWhile (/= '\n') out) of
            [] -> Nothing
            line -> Just line
        _ -> Nothing

-- | A revision given by git describe, without the v of the tag
withoutV :: String -> Maybe String
withoutV ('v' : rest@(d : _)) | isDigit d = Just rest
withoutV [] = Nothing
withoutV described = Just described
