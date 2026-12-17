-- | The client of an XSDB command server, which prepares a board and reads its memory while it runs.
module Runner.Xsdb (
    prepareBoard, prepareLimit,
    XsdbSession, withXsdbSession, xsdbCommand, attachToProcessor, readMemoryWords
) where

import Control.Exception (IOException, bracket, bracketOnError, try)
import Data.List (stripPrefix)
import Data.Word (Word32)
import Network.Socket
import Numeric (showHex)
import System.IO
import System.Timeout (timeout)
import Text.Read (readMaybe)

-- | The seconds the server has to reset the board and to load the bitstream.
prepareLimit :: Int
prepareLimit = 60

-- | The seconds the server has to answer any other command.
commandLimit :: Int
commandLimit = 10

-- | A connection to an XSDB command server, which answers each command line with a line that starts with okay or error.
newtype XsdbSession = XsdbSession Handle

-- | Runs the action on a connection to the server at the host and the port, and closes it at the end.
withXsdbSession :: String -> Int -> (XsdbSession -> IO (Either String a)) -> IO (Either String a)
withXsdbSession host port action = do
    result <- try (bracket open hClose (\handle -> hSetBuffering handle LineBuffering >> action (XsdbSession handle)))
    return (either (\err -> Left ("the XSDB server at " ++ host ++ ":" ++ show port ++ ": " ++ show (err :: IOException))) id result)

  where

    open = do
        addresses <- getAddrInfo (Just defaultHints { addrSocketType = Stream }) (Just host) (Just (show port))
        case addresses of
            [] -> ioError (userError ("no address for " ++ host))
            address : _ ->
                bracketOnError (socket (addrFamily address) Stream defaultProtocol) close $ \sock -> do
                    connect sock (addrAddress address)
                    socketToHandle sock ReadWriteMode

-- | Sends a command and gives the text after okay, or the message after error.
xsdbCommand :: XsdbSession -> String -> IO (Either String String)
xsdbCommand = commandWithin commandLimit

-- | Sends a command and waits for its answer the given seconds at most.
commandWithin :: Int -> XsdbSession -> String -> IO (Either String String)
commandWithin seconds (XsdbSession handle) text = do
    hPutStrLn handle text
    answer <- timeout (seconds * 1000000) (hGetLine handle)
    return $ case answer of
        Nothing -> Left (text ++ ": no answer in " ++ show seconds ++ " s")
        Just line -> case stripPrefix "okay" line of
            Just rest -> Right (dropWhile (== ' ') rest)
            Nothing -> Left (text ++ ": " ++ maybe line id (stripPrefix "error " line))

-- | Connects the session to the hw_server of the host and selects the Cortex-A9 processors of the PYNQ.
attachToProcessor :: XsdbSession -> IO (Either String ())
attachToProcessor session = do
    connected <- xsdbCommand session "connect -url tcp:localhost:3121"
    case connected of
        Left err -> return (Left err)
        Right _ -> fmap (const ()) <$> xsdbCommand session "targets -set -nocase -filter {name == \"APU\"}"

-- | Reads the given number of words of the memory of the target from the address, with mrd.
readMemoryWords :: XsdbSession -> Integer -> Int -> IO (Either String [Word32])
readMemoryWords _ _ 0 = return (Right [])
readMemoryWords session address count = do
    answer <- xsdbCommand session ("mrd -value 0x" ++ showHex address "" ++ " " ++ show count)
    return $ answer >>= \text ->
        case mapM readMaybe (words text) of
            Just values | length values == count -> Right values
            _ -> Left ("mrd gave " ++ take 80 text ++ " for " ++ show count ++ " words")

-- | Sources the script through the server at the host and the port, which runs from the root of the project.
prepareBoard :: String -> Int -> FilePath -> IO (Either String ())
prepareBoard host port script =
    withXsdbSession host port (\session -> fmap (const ()) <$> commandWithin prepareLimit session ("source {" ++ script ++ "}"))
