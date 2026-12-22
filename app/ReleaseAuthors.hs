{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (IOException, catch)
import Data.Char (isDigit, isSpace)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as T
import System.Environment (getArgs)
import System.Exit (ExitCode(..), die)

import Purebred.System.Process (outputToText, proc, readProcess)

main :: IO ()
main = run `catch` \err -> die (show (err :: IOException))
  where
    run = do
      args <- getArgs
      case args of
        [] -> printAuthors
        ["--help"] -> putStrLn usage
        _ -> die usage
    usage = "Usage: purebred-release-authors\n\
      \Print contributors since the latest reachable tag, or all history if untagged."

git :: [String] -> IO T.Text
git args = do
  (code, out, err) <- readProcess $
    proc "git" (["--no-pager", "-c", "i18n.logOutputEncoding=UTF-8"] <> args)
  case code of
    ExitSuccess -> pure (outputToText out)
    ExitFailure _ -> die (T.unpack (outputToText err))

printAuthors :: IO ()
printAuthors = do
  revision <- T.strip <$> git ["rev-parse", "--verify", "HEAD"]
  tags <- git ["tag", "--merged", T.unpack revision]
  range <- if T.null (T.strip tags)
    then pure revision
    else do
      tag <- T.strip <$> git ["describe", "--tags", "--abbrev=0", T.unpack revision]
      pure (tag <> ".." <> revision)
  shortlog <- git
    [ "shortlog", "-sn", "--group=author", "--group=trailer:co-authored-by"
    , T.unpack range, "--"
    ]
  let names = Set.fromList $
        fmap (T.dropWhile isSpace . T.dropWhile isDigit . T.stripStart)
          (T.lines shortlog)
  mapM_ T.putStrLn (Set.toAscList names)
