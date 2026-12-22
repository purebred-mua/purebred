{-# LANGUAGE OverloadedStrings #-}

module TestReleaseAuthors (tests) where

import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import System.Directory (createDirectory, findExecutable)
import System.Environment (getEnvironment)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess(..), proc, readCreateProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: TestTree
tests = testGroup "release author tool"
  [ testCase "untagged history includes all authors, sorted and deduplicated" $
      withRepository $ \git run _ -> do
        git ["commit", "--allow-empty", "--author", "Alice <alice@example.test>", "-m", "First"]
        git ["commit", "--allow-empty", "--author", "Alice <alice@example.test>", "-m", "Again"]
        run [] >>= (@?= (ExitSuccess, "Alice\nEarlier Author\n"))
  , testCase "latest reachable tag excludes earlier authors and honours coauthors and mailmap" $
      withRepository $ \git run directory -> do
        git ["tag", "previous"]
        git ["commit", "--allow-empty", "--author", "Zoë Author <zoe@example.test>", "-m",
          "Contribution\n\nCo-authored-by: Co Author <co@example.test>"]
        B.writeFile (directory </> ".mailmap") $ T.encodeUtf8
          "Canonical Author <canonical@example.test> Co Author <co@example.test>\n"
        createDirectory (directory </> "subdir")
        run ["subdir"] >>= (@?= (ExitSuccess, "Canonical Author\nZoë Author\n"))
        git ["tag", "-a", "new-release", "-m", "Release"]
        run [] >>= (@?= (ExitSuccess, ""))
  , testCase "outside a repository fails without printing names" $
      withSystemTempDirectory "purebred-authors" $ \directory -> do
        executable <- tool
        (code, out, _) <- readCreateProcessWithExitCode
          (proc executable []) { cwd = Just directory } ""
        out @?= ""
        case code of
          ExitFailure _ -> pure ()
          ExitSuccess -> assertFailure "expected failure outside a Git repository"
  ]

tool :: IO FilePath
tool = findExecutable "purebred-release-authors"
  >>= maybe (fail "purebred-release-authors is missing from PATH") pure

withRepository
  :: (([String] -> IO ()) -> ([FilePath] -> IO (ExitCode, T.Text)) -> FilePath -> IO ())
  -> IO ()
withRepository test = withSystemTempDirectory "purebred-authors" $ \directory -> do
  executable <- tool
  environment <- getEnvironment
  let overrides =
        [ ("GIT_CONFIG_NOSYSTEM", "1"), ("GIT_CONFIG_GLOBAL", "/dev/null")
        , ("GIT_AUTHOR_NAME", "Earlier Author"), ("GIT_AUTHOR_EMAIL", "earlier@example.test")
        , ("GIT_COMMITTER_NAME", "Release Maintainer")
        , ("GIT_COMMITTER_EMAIL", "maintainer@example.test")
        ]
      environment' = overrides <> filter (\(name, _) -> name `notElem` fmap fst overrides) environment
      git args = do
        (code, _, err) <- readCreateProcessWithExitCode
          (proc "git" args) { cwd = Just directory, env = Just environment' } ""
        case code of
          ExitSuccess -> pure ()
          ExitFailure _ -> assertFailure err
      run subdirectories = do
        (code, out, _) <- readCreateProcessWithExitCode
          (proc executable []) { cwd = Just (foldl (</>) directory subdirectories)
                               , env = Just environment' } ""
        pure (code, T.pack out)
  git ["init", "--quiet"]
  git ["-c", "commit.gpgsign=false", "commit", "--allow-empty", "-m", "Earlier release"]
  test git run directory
