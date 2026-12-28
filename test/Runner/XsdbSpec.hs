-- | The client of the XSDB command server, against a server of the test that answers late.
module Runner.XsdbSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forever, void)
import Network.Socket
import Runner.Xsdb
import System.IO
import Test.Hspec

-- | Runs the action with the port of a server that leaves the first command of its first connection without answer and,
-- once a second connection comes, answers it late through the first one; it answers every command of the second
-- connection with its own text.
withLateServer :: (Int -> IO a) -> IO a
withLateServer action =
    bracket (socket AF_INET Stream defaultProtocol) close $ \listener -> do
        setSocketOption listener ReuseAddr 1
        bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
        listen listener 2
        port <- socketPort listener
        void . forkIO . void $ (try (serve listener) :: IO (Either SomeException ()))
        action (fromIntegral port)

  where

    serve listener = do
        first <- connection listener
        _ <- hGetLine first
        second <- connection listener
        void (try (hPutStrLn first "okay late") :: IO (Either SomeException ()))
        forever (hGetLine second >>= \line -> hPutStrLn second ("okay " ++ line))

    connection listener = do
        (sock, _) <- accept listener
        handle <- socketToHandle sock ReadWriteMode
        hSetBuffering handle LineBuffering
        return handle

spec :: Spec
spec =
  describe "commandWithin" $ do
    it "opens another connection after a command with no answer, so its late answer is not that of the next command" $ do
      answers <- withLateServer $ \port -> withXsdbSession "127.0.0.1" port $ \session -> do
        first <- commandWithin 1 session "first"
        threadDelay 200000
        second <- xsdbCommand session "second"
        return (Right (first, second))
      answers `shouldBe` Right (Left "first: no answer in 1 s", Right "second")
