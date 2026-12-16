{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : GHC.Eventlog.Live.Types.Logs
Description : Representation of logs.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Types.Logs (
  -- * Logs
  SomeLogs (..),
  KnownLog (..),
  getLogConf,
  forEachKnownLog,

  -- * Log record superclass
  IsLogRecord,
  toLogRecord,

  -- * Generic log record type
  LogRecord (..),
) where

import Data.Aeson.Types (Encoding, KeyValue (..), KeyValueOmit (..), ToJSON (..), Value (..), pairs)
import Data.Default (Default)
import Data.Kind (Constraint, Type)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Eventlog.Live.Config
import GHC.Eventlog.Live.Types.Attribute (Attrs)
import GHC.Eventlog.Live.Types.Severity (Severity)
import GHC.Eventlog.Live.Types.Time (TimeUnixNano)
import GHC.Records (HasField (..))
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)

-------------------------------------------------------------------------------
-- SomeLogs
-------------------------------------------------------------------------------

type SomeLogs :: Type
data SomeLogs
  = forall log. (KnownLog log) => SomeLogs !(Proxy log) [LogRecord]

instance ToJSON SomeLogs where
  toJSON :: SomeLogs -> Value
  toJSON = Object . someLogsToKV

  toEncoding :: SomeLogs -> Encoding
  toEncoding = pairs . someLogsToKV

  omitField :: SomeLogs -> Bool
  omitField (SomeLogs _log logs) = null logs

someLogsToKV :: (KeyValueOmit e kv, Monoid kv) => SomeLogs -> kv
someLogsToKV (SomeLogs (log_ :: Proxy log) logs) =
  mconcat $
    [ "name" .= symbolVal log_
    , "logs" .?= logs
    -- "logs" is the unique property that identifies this type.
    ]
{-# INLINE someLogsToKV #-}

-------------------------------------------------------------------------------
-- KnownLog & Instances
-------------------------------------------------------------------------------

type KnownLog :: Symbol -> Constraint
class
  ( HasField log Logs (Maybe (GetLogConf log))
  , IsLogProcessorConfig (GetLogConf log)
  , Show (GetLogConf log)
  , Default (GetLogConf log)
  , KnownSymbol log
  ) =>
  KnownLog log
  where
  type GetLogConf log :: Type

{- |
Get the configuration for some `KnownLog` from the `Logs` record.
-}
getLogConf :: forall log. (KnownLog log) => Proxy log -> Logs -> Maybe (GetLogConf log)
getLogConf (_log :: Proxy log) = getField @log
{-# INLINE getLogConf #-}

{- |
Evaluate a function for each known log.
-}
forEachKnownLog :: (forall log. (KnownLog log) => Proxy log -> a) -> [a]
forEachKnownLog f =
  [ -- NOTE: This should be kept in sync with the list of logs.
    f (Proxy @"threadLabel")
  , f (Proxy @"userMarker")
  , f (Proxy @"userMessage")
  , f (Proxy @"internalLogMessage")
  ]

-- NOTE: This should be kept in sync with the list of logs.
--       Specifically, there should be a `KnownLog` instance for every log.

instance KnownLog "threadLabel" where
  type GetLogConf "threadLabel" = ThreadLabelLog

instance KnownLog "userMarker" where
  type GetLogConf "userMarker" = UserMarkerLog

instance KnownLog "userMessage" where
  type GetLogConf "userMessage" = UserMessageLog

instance KnownLog "internalLogMessage" where
  type GetLogConf "internalLogMessage" = InternalLogMessageLog

--------------------------------------------------------------------------------
-- Log Records
--------------------------------------------------------------------------------

{- |
A log record is any type that has the fields of the generic `LogRecord` type.
-}
type IsLogRecord l =
  ( HasField "value" l Text
  , HasField "timeUnixNano" l TimeUnixNano
  , HasField "maybeSeverity" l (Maybe Severity)
  , HasField "attrs" l Attrs
  )

toLogRecord :: (IsLogRecord l) => l -> LogRecord
toLogRecord l =
  LogRecord
    { value = l.value
    , timeUnixNano = l.timeUnixNano
    , maybeSeverity = l.maybeSeverity
    , attrs = l.attrs
    }

{- |
LogRecords combine a timestamp, message and a severity.
-}
data LogRecord = LogRecord
  { value :: !Text
  -- ^ The log message.
  , timeUnixNano :: !TimeUnixNano
  -- ^ The time at which the log was created.
  , maybeSeverity :: !(Maybe Severity)
  -- ^ The severity of the log.
  , attrs :: Attrs
  -- ^ A set of attributes.
  }
  deriving (Show)

instance ToJSON LogRecord where
  toJSON :: LogRecord -> Value
  toJSON = Object . logRecordToKV

  toEncoding :: LogRecord -> Encoding
  toEncoding = pairs . logRecordToKV

logRecordToKV :: (KeyValueOmit e kv, Monoid kv) => LogRecord -> kv
logRecordToKV l =
  mconcat $
    [ "value" .= l.value
    , "timeUnixNano" .?= l.timeUnixNano
    , "severity" .?= l.maybeSeverity
    , "attrs" .?= l.attrs
    ]
{-# INLINE logRecordToKV #-}
