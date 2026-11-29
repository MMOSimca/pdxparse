{-|
Module      : Main
Description : Golden-output test for the pdxparse executable

Runs pdxparse over the small hand-written game tree in @test/fixture@ and
compares every file it writes with the copy kept in @test/golden/expected@.
Any difference fails the test: a file that changed, one that is no longer
written, or a new one.

When a change to the output is intended, record it with

> cabal test --test-options=--accept

(or @stack test --test-arguments=--accept@, or by setting @PDXPARSE_ACCEPT=1@)
and review the resulting diff of @test/golden/expected@ before committing it.

The executable is taken from the @PDXPARSE_EXE@ environment variable if set,
and otherwise from the @PATH@, where cabal and stack put it for the test.
-}
module Main (main) where

import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString.Char8 as B
import Data.List (sort)
import Data.Maybe (isJust)

import System.Directory
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>), takeDirectory)
import System.IO (hPutStrLn, stderr)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, getCurrentPid)

-- | The fixture game tree is @test/fixture/\<game folder\>@. The folder has to
-- carry the game's own name, which is how pdxparse tells which game it is
-- reading.
gameFolder :: FilePath
gameFolder = "Hearts of Iron IV"

-- | Where the expected output is kept, relative to the package root.
expectedDir :: FilePath
expectedDir = "test" </> "golden" </> "expected"

main :: IO ()
main = do
    args <- getArgs
    acceptEnv <- lookupEnv "PDXPARSE_ACCEPT"
    let accept = "--accept" `elem` args || isJust acceptEnv
    root <- getCurrentDirectory
    exe <- findExe
    tmp <- freshTempDir
    let settingsPath = tmp </> "settings.yml"
    writeFile settingsPath (settingsFor (root </> "test"))
    (code, _out, err) <- readCreateProcessWithExitCode
        (proc exe ["--nowait", "--settings", settingsPath]) { cwd = Just tmp } ""
    when (code /= ExitSuccess) $ do
        hPutStrLn stderr ("pdxparse exited with " ++ show code ++ ":\n" ++ err)
        exitFailure
    let actualDir = tmp </> "output" </> gameFolder
    actualExists <- doesDirectoryExist actualDir
    unless actualExists $ do
        hPutStrLn stderr ("pdxparse wrote no output. Its messages:\n" ++ err)
        exitFailure
    if accept
        then do
            expectedExists <- doesDirectoryExist (root </> expectedDir)
            when expectedExists $ removeDirectoryRecursive (root </> expectedDir)
            files <- listFiles actualDir
            forM_ files $ \file -> do
                let dest = root </> expectedDir </> file
                createDirectoryIfMissing True (takeDirectory dest)
                B.writeFile dest . normalise =<< B.readFile (actualDir </> file)
            removeDirectoryRecursive tmp
            putStrLn ("Recorded " ++ show (length files) ++ " files in " ++ expectedDir)
        else do
            problems <- compareTrees (root </> expectedDir) actualDir
            if null problems
                then do
                    removeDirectoryRecursive tmp
                    putStrLn "Output matches the golden files."
                else do
                    mapM_ (hPutStrLn stderr) problems
                    hPutStrLn stderr $ unlines
                        [ ""
                        , show (length problems) ++ " file(s) differ from " ++ expectedDir ++ "."
                        , "The output of this run was left in " ++ actualDir
                        , "If the change is intended, record it with --accept (see test/Golden.hs)."
                        ]
                    exitFailure

-- | The settings file that points pdxparse at the fixture. Forward slashes
-- keep the path free of anything YAML would read as an escape.
settingsFor :: FilePath -> String
settingsFor testRoot = unlines
    [ "settings:"
    , "    steam_dir: \"" ++ map slash testRoot ++ "\""
    , "    steam_apps: \"fixture\""
    , "    game: \"" ++ gameFolder ++ "\""
    , "    language: \"english\""
    , "    version: \"fixture\""
    ]
    where
        slash '\\' = '/'
        slash c = c

findExe :: IO FilePath
findExe = do
    fromEnv <- lookupEnv "PDXPARSE_EXE"
    case fromEnv of
        Just path -> return path
        Nothing -> do
            found <- findExecutable "pdxparse"
            case found of
                Just path -> return path
                Nothing -> do
                    hPutStrLn stderr
                        "Cannot find the pdxparse executable; set PDXPARSE_EXE to its path."
                    exitFailure

-- | An empty directory of our own to run in, since pdxparse writes its output
-- under the directory it is run from.
freshTempDir :: IO FilePath
freshTempDir = do
    base <- getTemporaryDirectory
    pid <- getCurrentPid
    let dir = base </> ("pdxparse-golden-" ++ show pid)
    exists <- doesDirectoryExist dir
    when exists $ removeDirectoryRecursive dir
    createDirectoryIfMissing True dir
    return dir

-- | Every file under a directory, as paths relative to it with forward
-- slashes, in order.
listFiles :: FilePath -> IO [FilePath]
listFiles top = sort <$> go ""
    where
        go rel = do
            entries <- listDirectory (if null rel then top else top </> rel)
            fmap concat . forM entries $ \entry -> do
                let relEntry = if null rel then entry else rel ++ "/" ++ entry
                isDir <- doesDirectoryExist (top </> relEntry)
                if isDir then go relEntry else return [relEntry]

-- | Line endings are not part of what is being tested: the files are written
-- in text mode, and git may check the expected ones out either way.
normalise :: B.ByteString -> B.ByteString
normalise = B.filter (/= '\r')

-- | One line of complaint for each file that is missing, unexpected or
-- different, with the first line that differs for the last of those.
compareTrees :: FilePath -> FilePath -> IO [String]
compareTrees expected actual = do
    expectedExists <- doesDirectoryExist expected
    expectedFiles <- if expectedExists then listFiles expected else return []
    actualFiles <- listFiles actual
    let missing = [ "MISSING    " ++ f | f <- expectedFiles, f `notElem` actualFiles ]
        extra   = [ "UNEXPECTED " ++ f | f <- actualFiles, f `notElem` expectedFiles ]
    changed <- fmap concat . forM [ f | f <- expectedFiles, f `elem` actualFiles ] $ \f -> do
        want <- normalise <$> B.readFile (expected </> f)
        got <- normalise <$> B.readFile (actual </> f)
        return [ "DIFFERENT  " ++ f ++ firstDifference want got | want /= got ]
    return (missing ++ extra ++ changed)

firstDifference :: B.ByteString -> B.ByteString -> String
firstDifference want got = go (1 :: Int) (B.lines want) (B.lines got)
    where
        go n (w:ws) (g:gs)
            | w == g = go (n + 1) ws gs
            | otherwise = at n (B.unpack w) (B.unpack g)
        go n (w:_) [] = at n (B.unpack w) "(end of file)"
        go n [] (g:_) = at n "(end of file)" (B.unpack g)
        go _ [] [] = ""
        at n w g = "\n    line " ++ show n ++ "\n      expected: " ++ w ++ "\n      actual:   " ++ g
