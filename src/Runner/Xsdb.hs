-- | The client of an XSDB command server, which prepares a board and reads its memory while it runs.
module Runner.Xsdb (
    prepareBoard, prepareLimit,
    XsdbSession, withXsdbSession, xsdbCommand, commandWithin, attachToProcessor, readMemoryWords
) where

import Control.Exception (IOException, bracket, bracketOnError, try)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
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

-- | A session with an XSDB command server, which answers each command line with a line that starts with okay or error:
-- the host and the port of the server, its current connection, and whether it is attached to the processor.
data XsdbSession = XsdbSession String Int (IORef Handle) (IORef Bool)

-- | Runs the action on a session with the server at the host and the port, and closes its connection at the end.
withXsdbSession :: String -> Int -> (XsdbSession -> IO (Either String a)) -> IO (Either String a)
withXsdbSession host port action = do
    attached <- newIORef False
    result <- try (bracket (openConnection host port >>= newIORef) (\current -> readIORef current >>= hClose)
        (\current -> action (XsdbSession host port current attached)))
    return (either (\err -> Left ("the XSDB server at " ++ host ++ ":" ++ show port ++ ": " ++ show (err :: IOException))) id result)

-- | A connection to the server at the host and the port.
openConnection :: String -> Int -> IO Handle
openConnection host port = do
    addresses <- getAddrInfo (Just defaultHints { addrSocketType = Stream }) (Just host) (Just (show port))
    case addresses of
        [] -> ioError (userError ("no address for " ++ host))
        address : _ -> do
            handle <- bracketOnError (socket (addrFamily address) Stream defaultProtocol) close $ \sock -> do
                connect sock (addrAddress address)
                socketToHandle sock ReadWriteMode
            hSetBuffering handle LineBuffering
            return handle

-- | Sends a command and gives the text after okay, or the message after error.
xsdbCommand :: XsdbSession -> String -> IO (Either String String)
xsdbCommand = commandWithin commandLimit

-- | Sends a command and waits for its answer the given seconds at most. The server gives nothing that tells which
-- command a line answers, so a command with no answer in time ends its connection, and the session opens another,
-- attached again if it was: the late answer is never taken for that of the next command. A connection that fails is
-- an error of the command.
commandWithin :: Int -> XsdbSession -> String -> IO (Either String String)
commandWithin seconds (XsdbSession host port current attached) text = do
    attempt <- try $ do
        handle <- readIORef current
        answer <- exchange seconds handle text
        case answer of
            Nothing -> do
                hClose handle
                fresh <- openConnection host port
                writeIORef current fresh
                wasAttached <- readIORef attached
                if wasAttached then mapM_ (exchange commandLimit fresh) attachCommands else return ()
                return (Left (text ++ ": no answer in " ++ show seconds ++ " s"))
            Just line -> return $ case stripPrefix "okay" line of
                Just rest -> Right (dropWhile (== ' ') rest)
                Nothing -> Left (text ++ ": " ++ maybe line id (stripPrefix "error " line))
    return (either (\err -> Left (text ++ ": " ++ show (err :: IOException))) id attempt)

-- | Sends a line through a connection and gives the line that answers it, if it comes within the seconds.
exchange :: Int -> Handle -> String -> IO (Maybe String)
exchange seconds handle text = hPutStrLn handle text >> timeout (seconds * 1000000) (hGetLine handle)

-- | The commands that connect to the hw_server of the host and select the Cortex-A9 processors of the PYNQ.
attachCommands :: [String]
attachCommands = ["connect -url tcp:localhost:3121", "targets -set -nocase -filter {name == \"APU\"}"]

-- | Attaches the session to the processor, which it stays if its connection is opened again.
attachToProcessor :: XsdbSession -> IO (Either String ())
attachToProcessor session@(XsdbSession _ _ _ attached) = each attachCommands

  where

    -- | Each command once the one before it has been answered
    each commands = case commands of
        [] -> writeIORef attached True >> return (Right ())
        c : rest -> xsdbCommand session c >>= either (return . Left) (const (each rest))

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
