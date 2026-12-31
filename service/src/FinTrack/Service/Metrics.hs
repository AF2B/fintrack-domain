-- | The numbers that tell how the service is: rate, errors and duration of the requests,
-- and the memory of the program.
module FinTrack.Service.Metrics
  ( Metrics
  , new
  , observeRequest
  , application
  )
where

import Control.Monad (void)
import Data.Text (Text)
import Data.Text qualified as Text
import Network.HTTP.Types (hContentType, status200, status404)
import Network.Wai (Application, pathInfo, responseLBS)
import Prometheus (Histogram, Vector)
import Prometheus qualified
import Prometheus.Metric.GHC (ghcMetrics)

-- | The metrics of the requests.
newtype Metrics = Metrics (Vector (Text, Text) Histogram)

-- | Registers the metrics. A process does it once.
new :: IO Metrics
new = do
  void (Prometheus.register ghcMetrics)
  fmap Metrics . Prometheus.register . Prometheus.vector ("route", "status") $
    Prometheus.histogram
      ( Prometheus.Info
          "http_request_duration_seconds"
          "Duration of the HTTP requests; its count gives rate and errors."
      )
      Prometheus.defaultBuckets

-- | Records a finished request.
observeRequest
  :: Metrics
  -> Text
  -- ^ the pattern of the route, never the raw path
  -> Int
  -- ^ the status of the answer
  -> Double
  -- ^ how many seconds it took
  -> IO ()
observeRequest (Metrics requests) route status seconds =
  Prometheus.withLabel requests (route, Text.show status) (`Prometheus.observe` seconds)

-- | Answers @\/metrics@. Only the network of the services may reach it.
application :: Application
application request respond = case pathInfo request of
  ["metrics"] ->
    Prometheus.exportMetricsAsText
      >>= respond . responseLBS status200 [(hContentType, "text/plain; version=0.0.4")]
  _ -> respond (responseLBS status404 [] "")
