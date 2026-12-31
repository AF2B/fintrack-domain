-- | What the services of FinTrack share when they start: settings, log, metrics and the
-- two servers, one for the requests and one for who operates the service.
module FinTrack.Service
  ( Common (..)
  , commonSettings
  , start
  , today
  )
where

import Data.Text (Text)
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime (localDay)
import Data.Time.Zones (TZ, utcToLocalTimeTZ)
import FinTrack.Calendar (Date)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Service.Http (Service (..))
import FinTrack.Service.Log (Level)
import FinTrack.Service.Log qualified as Log
import FinTrack.Service.Metrics qualified as Metrics
import FinTrack.Service.Report (Destination, Identity (..))
import FinTrack.Service.Report qualified as Report
import FinTrack.Service.Server qualified as Server
import FinTrack.Service.Settings (Address, Settings)
import FinTrack.Service.Settings qualified as Settings
import Network.Wai (Application)
import System.IO (stdout)

-- | The settings that every service has.
data Common = Common
  { listen :: Address
  -- ^ where the requests come
  , admin :: Address
  -- ^ where the metrics are: never public
  , level :: Level
  , environment :: Text
  , reports :: Maybe Destination
  , zone :: TZ
  -- ^ decides which day it is
  }

-- | Reads the settings that every service has.
commonSettings
  :: Text
  -- ^ where to listen when nobody tells, such as @:8081@
  -> Text
  -- ^ the same for the metrics, such as @127.0.0.1:9091@
  -> Settings Common
commonSettings listen admin =
  Common
    <$> Settings.withDefault "LISTEN_ADDRESS" listen Settings.address
    <*> Settings.withDefault "ADMIN_ADDRESS" admin Settings.address
    <*> Settings.withDefault "LOG_LEVEL" "info" Settings.logLevel
    <*> Settings.withDefault "ENVIRONMENT" "development" Settings.text
    <*> Settings.withDefault "SENTRY_DSN" "" optionalDestination
    <*> Settings.withDefault "TIME_ZONE" "America/Sao_Paulo" Settings.timeZone
 where
  optionalDestination value = if value == "" then Right Nothing else Just <$> Report.destination value

-- | Runs a service until the system asks it to stop.
start
  :: Text
  -- ^ the version of the program
  -> Int
  -- ^ the longest time of an action, in seconds
  -> Common
  -> (Service -> IO Application)
  -- ^ builds what answers the requests
  -> IO ()
start release timeLimit common build = do
  console <- Log.toHandle common.level stdout
  Report.withReports Identity{environment = common.environment, release} common.reports console $ \logger -> do
    metrics <- Metrics.new
    application <- build Service{logger, metrics, timeLimit}
    Server.serve logger [(common.listen, application), (common.admin, Metrics.application)]

-- | The day where the owners live. A year that no calendar accepts is a broken clock.
today :: TZ -> IO Date
today zone = do
  now <- getCurrentTime
  maybe
    (fail "the clock of the machine is wrong")
    pure
    (Calendar.dateOf (localDay (utcToLocalTimeTZ zone now)))
