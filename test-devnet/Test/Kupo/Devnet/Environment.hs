-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.

-- | Start a cardano-testnet devnet and a Kupo that follows its block producer.
-- The executables @cardano-testnet@, @cardano-cli@ and @kupo@ must be on the PATH.
module Test.Kupo.Devnet.Environment
    ( Devnet (..)
    , withDevnet
    , poll
    , Wallet (..)
    , DevnetException (..)
    ) where

import Prelude

import Control.Concurrent
    ( threadDelay
    )
import Control.Exception.Safe
    ( Exception
    , bracket
    , handleIO
    , onException
    , throwIO
    , try
    , tryJust
    )
import Control.Monad
    ( filterM
    , forM_
    , unless
    , void
    , when
    )
import Data.Aeson
    ( FromJSON (..)
    , (.:)
    )
import Data.Bifunctor
    ( first
    )
import Data.Foldable
    ( traverse_
    )
import Data.IORef
    ( IORef
    , newIORef
    , readIORef
    )
import Data.Maybe
    ( isJust
    , isNothing
    , mapMaybe
    )
import Data.Text
    ( Text
    )
import GHC.Clock
    ( getMonotonicTime
    )
import Network.HTTP.Client
    ( HttpException
    , defaultManagerSettings
    , newManager
    )
import Network.Socket
    ( Family (..)
    , SockAddr (..)
    , SocketType (..)
    , bind
    , close
    , defaultProtocol
    , socket
    , socketPort
    , tupleToHostAddress
    )
import System.Directory
    ( createDirectory
    , doesDirectoryExist
    , doesFileExist
    , findExecutable
    , listDirectory
    , removePathForcibly
    )
import System.Exit
    ( ExitCode
    )
import System.FilePath
    ( (</>)
    )
import System.IO
    ( IOMode (..)
    , stderr
    , withBinaryFile
    )
import System.IO.Temp
    ( createTempDirectory
    )
import System.Posix.Signals
    ( Signal
    , sigINT
    , sigKILL
    , sigTERM
    , signalProcess
    )
import System.Posix.Types
    ( ProcessID
    )
import System.Process.Typed
    ( Process
    , ProcessConfig
    , getExitCode
    , getPid
    , nullStream
    , proc
    , setNewSession
    , setStderr
    , setStdin
    , setStdout
    , startProcess
    , stopProcess
    , useHandleOpen
    )
import Test.Kupo.Devnet.CardanoCli
    ( Node (..)
    )
import Test.Kupo.Devnet.KupoApi
    ( ConnectionStatus (..)
    , Health (..)
    , KupoServer (..)
    , getHealth
    )
import Text.Read
    ( readMaybe
    )

import qualified Data.Aeson as Json
import qualified Data.ByteString.Char8 as B8
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.IO as T

-- | A running devnet: cardano-testnet nodes and a Kupo that follows the block producer.
data Devnet = Devnet
    { node :: Node
    -- ^ The block producer.
    , wallet :: Wallet
    -- ^ The first wallet that cardano-testnet funds at genesis.
    , kupo :: KupoServer
    -- ^ The Kupo that follows the block producer.
    , workDir :: FilePath
    -- ^ The temporary directory that holds every file and log of the devnet.
    , hasFailedTest :: IORef Bool
    -- ^ Set it when a test fails: the devnet then prints its logs once, when it stops.
    }

-- | Run an action against a fresh devnet, then stop every process and remove the devnet's files.
withDevnet
    :: (Devnet -> IO a)
    -- ^ The action to run while the devnet is up.
    -> IO a
withDevnet action = do
    requireExecutables ["cardano-testnet", "cardano-cli", "kupo"]
    hasFailedTest <- newIORef False
    -- A short directory keeps node socket paths within the 108-byte limit of Unix sockets.
    bracket (createTempDirectory "/tmp" "kupo-devnet") removePathForcibly $ \dir -> do
        let run = withTestnet dir $ \Testnet{testnetNode, testnetNodeConfig, testnetWallet} ->
                withKupo dir testnetNode testnetNodeConfig $ \server ->
                    action Devnet
                        { node = testnetNode
                        , wallet = testnetWallet
                        , kupo = server
                        , workDir = dir
                        , hasFailedTest
                        }
        result <- run `onException` printLogTails dir
        isFailed <- readIORef hasFailedTest
        when isFailed $ printLogTails dir
        pure result

-- | Poll every half second until the probe returns 'Right'.
-- On timeout, throw 'PollTimeout' with the last 'Left' reason.
poll
    :: Text
    -- ^ What the probe waits for, for the timeout message.
    -> Int
    -- ^ The timeout in seconds.
    -> IO (Either Text a)
    -- ^ The probe: 'Left' says why it is not ready yet.
    -> IO a
poll what seconds probe = do
    deadline <- (+ fromIntegral seconds) <$> getMonotonicTime
    let retry reason = do
            now <- getMonotonicTime
            unless (now < deadline) $ throwIO $ PollTimeout what seconds reason
            threadDelay 500_000
            loop
        loop = probe >>= either retry pure
    loop

-- | A wallet that cardano-testnet funds at genesis.
data Wallet = Wallet
    { walletAddress :: Text
    , walletSigningKey :: FilePath
    , walletVerificationKey :: FilePath
    } deriving (Eq, Show)

instance FromJSON Wallet where
    parseJSON = Json.withObject "Wallet" $ \o -> Wallet
        <$> o .: "address"
        <*> o .: "signingKeyFile"
        <*> o .: "verificationKeyFile"

-- | Print the last lines of every log of the devnet to stderr.
printLogTails
    :: FilePath
    -- ^ The devnet's working directory.
    -> IO ()
printLogTails dir = do
    files <- logFiles dir
    forM_ files $ \file -> handleIO (T.hPutStrLn stderr . ("Cannot read a log: " <>) . T.show) $ do
        content <- B8.readFile file
        T.hPutStrLn stderr $ "==> " <> T.pack file <> " <=="
        T.hPutStr stderr . T.decodeUtf8Lenient . B8.unlines . lastLines $ B8.lines content
  where
    lastLines xs = drop (length xs - 200) xs

-- | Why the devnet failed to start, or what a wait on it did not see in time.
data DevnetException
    = ExecutablesNotFound [String]
    -- ^ The executables that are not on the PATH.
    | ProcessExited String ExitCode
    -- ^ A devnet process exited before the tests ended.
    | PollTimeout Text Int Text
    -- ^ What 'poll' waited for, its timeout in seconds and the last reason it was not ready.
    deriving (Show)

instance Exception DevnetException

requireExecutables :: [String] -> IO ()
requireExecutables names = do
    missing <- filterM (fmap isNothing . findExecutable) names
    unless (null missing) $ throwIO $ ExecutablesNotFound missing

--
-- cardano-testnet
--

data Testnet = Testnet
    { testnetNode :: Node
    , testnetNodeConfig :: FilePath
    , testnetWallet :: Wallet
    }

withTestnet :: FilePath -> (Testnet -> IO a) -> IO a
withTestnet dir action =
    bracket startTestnet stopTestnet $ \(process, _) -> do
        Manifest{manifestMagic, manifestProducerSocket, manifestNodeConfig, manifestWallet} <-
            poll "the cardano-testnet manifest" 600 $ readManifest process
        action Testnet
            { testnetNode = Node
                { nodeSocket = outputDir </> manifestProducerSocket
                , networkMagic = manifestMagic
                }
            , testnetNodeConfig = outputDir </> manifestNodeConfig
            , testnetWallet = manifestWallet
                { walletSigningKey = outputDir </> walletSigningKey manifestWallet
                , walletVerificationKey = outputDir </> walletVerificationKey manifestWallet
                }
            }
  where
    outputDir = testnetDir dir

    -- The nodes run in process groups of their own, but stay in the session of cardano-testnet.
    startTestnet = do
        let config = setNewSession True $ proc "cardano-testnet" ["cardano", "--output-dir", outputDir]
        process <- startLogged (dir </> testnetLog) config
        session <- getPid process
        pure (process, session)

    -- cardano-testnet writes its manifest last, once every node is up.
    readManifest process = do
        throwIfExited "cardano-testnet" process
        let file = outputDir </> "manifest.json"
        isWritten <- doesFileExist file
        if isWritten
            then first T.pack <$> Json.eitherDecodeFileStrict file
            else pure $ Left $ T.pack file <> " does not exist"

-- | Interrupt cardano-testnet, which then stops its nodes, and send whatever is left of its session SIGTERM, then SIGKILL.
-- Every wait is bounded, since cleanup runs with asynchronous exceptions masked.
stopTestnet :: (Process () () (), Maybe ProcessID) -> IO ()
stopTestnet (process, session) = do
    forM_ session $ \leader -> do
        let members = sessionMembers leader
        running <- getPid process
        forM_ running $ \pid -> do
            signalQuietly sigINT pid
            void $ waitUntil 60 $ null <$> members
        forM_ [sigTERM, sigKILL] $ \signal -> do
            members >>= traverse_ (signalQuietly signal)
            void $ waitUntil 10 $ null <$> members
    releaseIfExited process

-- | The processes of a session that still run; a zombie has stopped already.
sessionMembers :: ProcessID -> IO [ProcessID]
sessionMembers session = handleIO (const $ pure []) $ do
    pids <- mapMaybe (fmap fromIntegral . readMaybe @Int) <$> listDirectory "/proc"
    filterM isRunningMember pids
  where
    isRunningMember pid = handleIO (const $ pure False) $ do
        stat <- B8.readFile $ "/proc" </> show pid </> "stat"
        -- The fields after the command name, which can hold spaces and parentheses itself.
        pure $ case B8.words . snd $ B8.spanEnd (/= ')') stat of
            state : _parent : _group : sessionId : _ ->
                state `notElem` ["Z", "X"] && B8.readInt sessionId == Just (fromIntegral session, "")
            _ -> False

-- | The parts of cardano-testnet's @manifest.json@ that the devnet needs.
-- Its paths are relative to the cardano-testnet output directory.
data Manifest = Manifest
    { manifestMagic :: Int
    , manifestProducerSocket :: FilePath
    , manifestNodeConfig :: FilePath
    , manifestWallet :: Wallet
    -- ^ The first wallet that the manifest lists.
    }

instance FromJSON Manifest where
    parseJSON = Json.withObject "Manifest" $ \o -> do
        network <- o .: "network"
        paths <- o .: "paths"
        nodes <- o .: "nodes"
        roles <- traverse (.: "role") nodes
        producer <- case [n | (n, "spo" :: Text) <- zip nodes roles] of
            n : _ -> pure n
            [] -> fail "the manifest lists no block-producing (spo) node"
        wallets <- o .: "wallets"
        firstWallet <- case wallets of
            wallet : _ -> pure wallet
            [] -> fail "the manifest lists no wallet"
        Manifest
            <$> network .: "magic"
            <*> producer .: "socketPath"
            <*> paths .: "nodeConfigFile"
            <*> pure firstWallet

--
-- Kupo
--

withKupo :: FilePath -> Node -> FilePath -> (KupoServer -> IO a) -> IO a
withKupo dir Node{nodeSocket} nodeConfig action = do
    manager <- newManager defaultManagerSettings
    -- Another process can take the free port before Kupo binds it, so a Kupo that exits during startup gets a second try.
    firstAttempt <- startKupo manager
    either (const $ startKupo manager >>= either throwIO pure) pure firstAttempt
  where
    startKupo manager = do
        port <- getFreePort
        let server = KupoServer{kupoManager = manager, kupoPort = port}
            databaseDir = dir </> "kupo"
            args =
                [ "--node-socket", nodeSocket
                , "--node-config", nodeConfig
                , "--since", "origin"
                , "--match", "*"
                , "--workdir", databaseDir
                , "--host", "127.0.0.1"
                , "--port", show port
                ]
        removePathForcibly databaseDir
        createDirectory databaseDir
        bracket (startLogged (dir </> kupoLog) $ proc "kupo" args) stopKupo $ \process -> do
            startup <- tryJust exitedDuringStartup $
                poll "Kupo to connect to the node" 120 $ probeConnection process server
            traverse (const $ action server) startup

    exitedDuringStartup = \case
        exception@ProcessExited{} -> Just exception
        _ -> Nothing

    probeConnection process server = do
        throwIfExited "kupo" process
        either (Left . T.show @HttpException) checkConnected <$> try (getHealth server)

    checkConnected Health{connectionStatus}
        | connectionStatus == Connected = Right ()
        | otherwise = Left "Kupo is not connected to the node"

-- | Send Kupo SIGTERM, then SIGKILL, with a bounded wait after each.
stopKupo :: Process () () () -> IO ()
stopKupo process = do
    forM_ [sigTERM, sigKILL] $ \signal -> do
        getPid process >>= traverse_ (signalQuietly signal)
        void $ waitUntil 10 $ isJust <$> getExitCode process
    releaseIfExited process

-- | Ask the system for a free port on the loopback interface.
getFreePort :: IO Int
getFreePort =
    bracket (socket AF_INET Stream defaultProtocol) close $ \sock -> do
        bind sock $ SockAddrInet 0 $ tupleToHostAddress (127, 0, 0, 1)
        fromIntegral <$> socketPort sock

--
-- Processes and logs
--

-- | Start a process that appends its output to a log file.
-- The log handle closes once the process has started, since GHC locks files open for writing against reading.
startLogged :: FilePath -> ProcessConfig () () () -> IO (Process () () ())
startLogged file config =
    withBinaryFile file AppendMode $ \logHandle ->
        startProcess
            . setStdin nullStream
            . setStdout (useHandleOpen logHandle)
            . setStderr (useHandleOpen logHandle)
            $ config

throwIfExited :: String -> Process () () () -> IO ()
throwIfExited name process =
    getExitCode process >>= traverse_ (throwIO . ProcessExited name)

-- | Send a signal, ignoring a process that is gone already.
signalQuietly :: Signal -> ProcessID -> IO ()
signalQuietly signal pid =
    handleIO (const $ pure ()) $ signalProcess signal pid

-- | Check the condition every half second until it holds or the time is up, and tell whether it holds.
waitUntil :: Int -> IO Bool -> IO Bool
waitUntil seconds doCheck = go (2 * seconds)
  where
    go triesLeft = do
        isReady <- doCheck
        if isReady || triesLeft <= 0
            then pure isReady
            else threadDelay 500_000 >> go (triesLeft - 1 :: Int)

-- | Release the resources of a process that has exited; never wait for one that still runs.
releaseIfExited :: Process () () () -> IO ()
releaseIfExited process = do
    hasExited <- isJust <$> getExitCode process
    when hasExited $ stopProcess process

logFiles :: FilePath -> IO [FilePath]
logFiles dir = do
    nodeDirs <- nodeLogDirs $ testnetDir dir
    filterM doesFileExist $
        [dir </> testnetLog, dir </> kupoLog]
            <> [nodeDir </> file | nodeDir <- nodeDirs, file <- ["stdout.log", "stderr.log"]]

-- | The directories where cardano-testnet keeps the logs of each node.
nodeLogDirs :: FilePath -> IO [FilePath]
nodeLogDirs outputDir = do
    let logsDir = outputDir </> "logs"
    hasLogs <- doesDirectoryExist logsDir
    fmap (logsDir </>) <$> if hasLogs then listDirectory logsDir else pure []

testnetDir :: FilePath -> FilePath
testnetDir dir = dir </> "testnet"

testnetLog :: FilePath
testnetLog = "cardano-testnet.log"

kupoLog :: FilePath
kupoLog = "kupo.log"
