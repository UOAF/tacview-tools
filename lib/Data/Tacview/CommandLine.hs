-- | Command line handling whose text is always UTF-8.
--
-- 'String' IO encodes with the current locale, and fails on characters that the locale lacks.
-- The base and optparse-applicative libraries both use it, so do their printing ourselves.
module Data.Tacview.CommandLine (runMain, argText) where

import Control.Exception
import Control.Monad
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Data.Text.IO.Utf8 qualified as T
import GHC.Conc (setUncaughtExceptionHandler)
import GHC.Foreign qualified as GHC
import GHC.IO.Encoding (getFileSystemEncoding)
import Options.Applicative
import System.Environment
import System.Exit
import System.IO
import System.Info

-- | Parse the command line using the given description and parser,
-- then run the given action with the results.
runMain :: String -> Parser a -> (a -> IO ()) -> IO ()
runMain desc parser run = do
    setUncaughtExceptionHandler printUncaught
    let parseInfo = info (parser <**> helper) $ progDesc desc
    args <- getArgs
    name <- getProgName
    case execParserPure (prefs showHelpOnError) parseInfo args of
        Success a -> run a
        Failure f -> do
            let (msg, code) = renderFailure f name
            T.hPutStrLn (if code == ExitSuccess then stdout else stderr) $ T.pack msg
            exitWith code
        CompletionInvoked c -> execCompletion c name >>= T.putStr . T.pack

printUncaught :: SomeException -> IO ()
printUncaught e = do
    name <- getProgName
    -- There's nobody left to tell if these fail.
    void . try @IOException $ hFlush stdout
    void . try @IOException $ do
        T.hPutStrLn stderr . T.pack $ name <> ": Uncaught exception " <> displayExceptionWithInfo e
        hFlush stderr

-- | Decode an argument as UTF-8.
--
-- Outside Windows, arguments are bytes which GHC decodes with the locale. Undo that.
argText :: String -> IO Text
argText s
    | os == "mingw32" = pure $ T.pack s
    | otherwise = do
        enc <- getFileSystemEncoding
        T.decodeUtf8Lenient <$> GHC.withCStringLen enc s BS.packCStringLen
