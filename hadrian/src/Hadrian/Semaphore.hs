-- | Hadrian as a jobserver for GHC's @-jsem@ flag (GHC proposal #540).
--
-- Hadrian owns a semaphore with as many tokens as Shake has threads. Every
-- @ghc --make@ invocation is started while Hadrian holds one token on its
-- behalf (the /implicit token/ of the jobserver protocol); GHC can then
-- acquire further tokens from the semaphore to compile modules in parallel.
-- This bounds the total number of modules being compiled concurrently by all
-- @ghc --make@ invocations by Shake's @-j@ setting.
--
-- The semaphore is only created on first use, so Hadrian invocations which
-- never run @ghc --make@ do not create any system resources.
--
-- See Note [GHC make mode] in "Rules.Compile".
module Hadrian.Semaphore (
    JobServer, newJobServer, destroyJobServer, JobServerSetting (..),
    withJobServerToken, jobServerIdentifier, isJobServerArg,
    jobServerCompatible
    ) where

import Control.Concurrent.MVar
import Data.List (isInfixOf)
import Data.Version
import Development.Shake
import System.IO

import qualified System.Semaphore as Sem

import Hadrian.Utilities

-- | A lazily created jobserver semaphore.
data JobServer = JobServer
    { jsTokens :: !Int
      -- ^ Number of tokens to create the semaphore with.
    , jsState  :: !(MVar (Maybe (Either String Sem.ServerSemaphore)))
      -- ^ 'Nothing' until first use.
    }

-- | How the jobserver is made available to rules via 'shakeExtra'.
newtype JobServerSetting = JobServerSetting (Maybe JobServer)

-- | Make a jobserver with the given number of tokens. The underlying system
-- semaphore is only created on first use.
newJobServer :: Int -> IO JobServer
newJobServer n = JobServer (max 1 n) <$> newMVar Nothing

-- | Release the system resources of the jobserver, if it was ever used.
destroyJobServer :: JobServer -> IO ()
destroyJobServer js = modifyMVar_ (jsState js) $ \st -> do
    case st of
        Just (Right sem) -> Sem.destroyServerSemaphore sem
        _                -> return ()
    return Nothing

-- | Prefix of the semaphore name. Used by 'isJobServerArg' to recognise the
-- semaphore identifier on a command line.
semaphorePrefix :: String
semaphorePrefix = "hadrian-jsem"

getServerSemaphore :: JobServer -> IO (Either String Sem.ServerSemaphore)
getServerSemaphore js = modifyMVar (jsState js) $ \st -> case st of
    Just r  -> return (st, r)
    Nothing -> do
        r <- either (Left . show) Right <$>
                 Sem.freshSemaphore semaphorePrefix (jsTokens js)
        case r of
            Left err -> hPutStrLn stderr $
                "Warning: could not create jobserver semaphore, " ++
                "compiling without -jsem: " ++ err
            Right _  -> return ()
        return (Just r, r)

getJobServer :: Action (Maybe JobServer)
getJobServer = do
    JobServerSetting mjs <- userSetting (JobServerSetting Nothing)
    return mjs

-- | The identifier to pass to GHC's @-jsem@ flag, or 'Nothing' if there is no
-- usable jobserver.
jobServerIdentifier :: Action (Maybe String)
jobServerIdentifier = getJobServer >>= \case
    Nothing -> return Nothing
    Just js -> liftIO (getServerSemaphore js) <&> \case
        Left  _   -> Nothing
        Right sem -> Just . Sem.semaphoreIdentifier . Sem.clientSemaphoreName
                          $ Sem.serverClientSemaphore sem

-- | Run an action (which starts a jobclient) while holding one token of the
-- jobserver semaphore: the implicit token of the jobserver protocol.
withJobServerToken :: Action a -> Action a
withJobServerToken act = getJobServer >>= \case
    Nothing -> act
    Just js -> liftIO (getServerSemaphore js) >>= \case
        Left _    -> act
        Right sem -> do
            let client = Sem.serverClientSemaphore sem
            actionBracket (Sem.waitOnSemaphore client)
                          Sem.releaseSemaphoreToken
                          (const act)

-- | Does this command line argument refer to the jobserver? Such arguments
-- change on every Hadrian invocation, so must not be tracked.
isJobServerArg :: String -> Bool
isJobServerArg arg = arg == "-jsem" || semaphorePrefix `isInfixOf` arg

-- | Can a jobclient built against the given version of @semaphore-compat@
-- talk to Hadrian's jobserver?
--
-- @semaphore-compat < 2@ only speaks protocol version 1, @semaphore-compat@
-- 2.x speaks the same protocol as the version Hadrian is built with (version
-- 2 on POSIX platforms, version 1 on Windows).
jobServerCompatible :: Version -> Bool
jobServerCompatible clientLibVersion =
    Sem.versionsAreCompatible clientProtocol Sem.semaphoreVersion
  where
    clientProtocol
      | take 1 (versionBranch clientLibVersion) >= [2] = Sem.semaphoreVersion
      | otherwise = Sem.SemaphoreProtocolVersion 1
