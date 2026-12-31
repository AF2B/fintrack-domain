-- | Listens on the network and ends cleanly: the requests in progress finish first.
module FinTrack.Service.Server
  ( serve
  , serveUntil
  )
where

import Control.Concurrent.Async (mapConcurrently_, withAsync)
import Control.Concurrent.STM (STM, atomically, check, newTVarIO, readTVar, writeTVar)
import Control.Exception (bracket)
import Data.Aeson ((.=))
import Data.Streaming.Network (bindPortTCP)
import Data.String (fromString)
import Data.Text qualified as Text
import FinTrack.Service.Log (Logger)
import FinTrack.Service.Log qualified as Log
import FinTrack.Service.Settings (Address (..))
import Network.Socket (Socket, close)
import Network.Wai (Application)
import Network.Wai.Handler.Warp qualified as Warp
import System.Posix.Signals (Handler (CatchOnce), installHandler, sigINT, sigTERM)

-- | Answers on every address until the system asks the program to stop.
serve :: Logger -> [(Address, Application)] -> IO ()
serve logger applications = do
  isStopping <- newTVarIO False
  let stop = CatchOnce (atomically (writeTVar isStopping True))
  mapM_ (\signal -> installHandler signal stop Nothing) [sigINT, sigTERM]
  serveUntil (readTVar isStopping >>= check) logger applications

-- | Answers on every address until something happens.
serveUntil :: STM () -> Logger -> [(Address, Application)] -> IO ()
serveUntil stopped logger = mapConcurrently_ $ \(address, application) ->
  bracket (listenOn address) close $ \socket -> do
    Log.info logger "listening" ["host" .= address.host, "port" .= address.port]
    withAsync (atomically stopped >> Log.info logger "shutting down" [] >> close socket) $ \_ ->
      Warp.runSettingsSocket settings socket application
 where
  settings =
    Warp.setGracefulShutdownTimeout (Just shutdownSeconds)
      . Warp.setTimeout idleSeconds
      . Warp.setMaxTotalHeaderLength maximumHeaderBytes
      . Warp.setMaximumBodyFlush (Just maximumRefusedBytes)
      . Warp.setServerName ""
      . Warp.setOnException (\_ _ -> pure ()) -- broken connections of the clients
      $ Warp.defaultSettings
  shutdownSeconds = 20
  idleSeconds = 60
  maximumHeaderBytes = 64 * 1024
  -- A file that is too large is refused before it arrives. Whoever sends it only reads the
  -- answer at the end, so the rest is received and thrown away.
  maximumRefusedBytes = 128 * 1024 * 1024

listenOn :: Address -> IO Socket
listenOn address =
  bindPortTCP
    address.port
    (fromString (if Text.null address.host then "*" else Text.unpack address.host))
