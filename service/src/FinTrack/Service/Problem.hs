-- | What a service answers when it cannot do what was asked, as RFC 9457 defines.
module FinTrack.Service.Problem
  ( -- * Problems
    Problem (..)
  , badRequest
  , unauthenticated
  , notFound
  , tooLarge
  , invalidValue
  , unavailable
  , internalError

    -- * Failures
  , Failure (..)
  , failure
  , invalidFields
  , LineError (..)
  , Place (..)
  , invalidLines
  , body
  )
where

import Data.Aeson (Value, object, (.=))
import Data.Text (Text)

-- | An error that the caller may see. The code is stable: callers compare it, and never
-- the title. The internal details stay in the log.
data Problem = Problem
  { status :: Int
  , code :: Text
  , title :: Text
  }
  deriving stock (Show, Eq)

-- | The request cannot be read.
badRequest :: Problem
badRequest = Problem 400 "invalid_request" "The request cannot be read"

-- | The request does not tell whose data it wants.
unauthenticated :: Problem
unauthenticated = Problem 401 "unauthenticated" "The request has no owner"

-- | There is nothing with that identifier.
notFound :: Problem
notFound = Problem 404 "not_found" "The resource does not exist"

-- | The body is above the limit of the route.
tooLarge :: Problem
tooLarge = Problem 413 "too_large" "The request is too large"

-- | The request can be read, and some of its values cannot be accepted.
invalidValue :: Problem
invalidValue = Problem 422 "invalid_value" "Some values are not valid"

-- | The service cannot work now.
unavailable :: Problem
unavailable = Problem 503 "unavailable" "The service is not ready"

-- | A defect or a dependency that failed. The log has the cause.
internalError :: Problem
internalError = Problem 500 "internal_error" "Something went wrong"

-- | A problem and what is wrong in the input, when there is something.
data Failure = Failure
  { problem :: Problem
  , fields :: [Text]
  -- ^ names of the values that are not valid
  , lines :: [LineError]
  -- ^ lines of a file that are not valid
  }
  deriving stock (Show, Eq)

-- | A problem without any detail.
failure :: Problem -> Failure
failure problem = Failure{problem, fields = [], lines = []}

-- | Values of the request that are not valid.
invalidFields :: [Text] -> Failure
invalidFields fields = (failure invalidValue){fields}

-- | What is wrong in a line of a file.
data LineError = LineError
  { place :: Place
  , line :: Int
  , column :: Text
  -- ^ the name of the column that is not valid
  }
  deriving stock (Show, Eq)

-- | Where the line is.
data Place
  = -- | in a file, when many can be sent together
    InFile Text
  | -- | in a sheet of the only file
    InSheet Text
  deriving stock (Show, Eq)

-- | Lines of a file that are not valid. Only the first hundred are told: the answer
-- stays readable when the whole file is wrong.
invalidLines :: [LineError] -> Failure
invalidLines lines' = (failure invalidValue){lines = take maximumReported lines'}
 where
  maximumReported = 100

-- | The answer that the caller receives.
body
  :: Text
  -- ^ the identifier of the request, to find it in the log
  -> Failure
  -> Value
body request failed =
  object $
    [ "title" .= failed.problem.title
    , "status" .= failed.problem.status
    , "code" .= failed.problem.code
    , "request_id" .= request
    ]
      <> ["fields" .= failed.fields | not (null failed.fields)]
      <> ["lines" .= map lineBody failed.lines | not (null failed.lines)]
 where
  lineBody invalid = object [placeOf invalid.place, "line" .= invalid.line, "column" .= invalid.column]
  placeOf = \case
    InFile name -> "file" .= name
    InSheet name -> "sheet" .= name
