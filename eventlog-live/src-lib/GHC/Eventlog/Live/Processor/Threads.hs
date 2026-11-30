{-# OPTIONS_GHC -Wno-orphans #-}

{- |
Module      : GHC.Eventlog.Live.Processor.Threads
Description : Thread Event Processors for OTLP.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Processor.Threads (
  processThreadEvents,
)
where

import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Trans.Class (MonadTrans (..))
import Data.DList (DList)
import Data.DList qualified as D
import Data.Machine (ProcessT, asParts, fitM, mapping, (~>))
import Data.Machine.Fanout (fanout)
import Data.Proxy (Proxy (..))
import GHC.Eventlog.Live.Config (FullConfig (..))
import GHC.Eventlog.Live.Config qualified as C
import GHC.Eventlog.Live.Logger (Logger)
import GHC.Eventlog.Live.Machine.Analysis.Capability (CapabilityUsageSpan, GCSpan, MutatorSpan)
import GHC.Eventlog.Live.Machine.Analysis.Capability qualified as M
import GHC.Eventlog.Live.Machine.Analysis.Thread (ThreadStateSpan)
import GHC.Eventlog.Live.Machine.Analysis.Thread qualified as M
import GHC.Eventlog.Live.Machine.Core (Tick)
import GHC.Eventlog.Live.Machine.Core qualified as M
import GHC.Eventlog.Live.Machine.Validate (validateOrder)
import GHC.Eventlog.Live.Machine.WithMetaData (WithMetaDataT)
import GHC.Eventlog.Live.Processor.Core (runIf)
import GHC.Eventlog.Live.Processor.Core.Metrics qualified as CM
import GHC.Eventlog.Live.Processor.Core.Traces qualified as CT
import GHC.Eventlog.Live.Types.Metrics (SomeMetrics, toMetric)
import GHC.Eventlog.Live.Types.Traces (SomeSpans (..))
import GHC.RTS.Events (Event (..))

data ABC a b c = A !a | B !b | C !c

processThreadEvents ::
  (MonadIO m) =>
  Logger m ->
  FullConfig ->
  ProcessT (WithMetaDataT m) (Tick Event) (Tick (DList (Either SomeMetrics SomeSpans)))
processThreadEvents logger fullConfig =
  runIf (shouldProcessThreadEvents fullConfig) $
    M.sortByTicks (.evTime) fullConfig.eventlogFlushIntervalX
      ~> M.liftTick
        ( fanout
            [ fitM lift (validateOrder logger (.evTime))
            , runIf (shouldComputeCapabilityUsageSpan fullConfig) $
                M.processGCSpans logger
                  ~> mapping (D.singleton . A)
            , runIf (shouldComputeThreadStateSpan fullConfig) $
                M.processThreadStateSpans logger
                  ~> fanout
                    [ M.asMutatorSpans
                        ~> mapping (D.singleton . B)
                    , mapping (D.singleton . C)
                    ]
            ]
        )
      ~> M.liftTick (asParts ~> mapping repackCapabilityUsageSpanOrThreadStateSpan)
      ~> fanout
        [ M.liftTick (mapping leftToMaybe ~> asParts)
            ~> M.fanoutTick
              [ M.liftTick M.processCapabilityUsageDuration
                  ~> M.fanoutTick
                    [ CM.process (Proxy @"capabilityUsage") (mapping toMetric) fullConfig
                        ~> M.liftTick (mapping D.singleton)
                    , CM.process (Proxy @"productivity") (M.processProductivity ~> mapping (fmap (* 100.0) . toMetric)) fullConfig
                        ~> M.liftTick (mapping D.singleton)
                    ]
                  ~> mapping (fmap (fmap Left))
              , CT.process (Proxy @"capabilityUsage") fullConfig
                  ~> M.liftTick (mapping (D.singleton . Right))
              ]
        , M.liftTick (mapping rightToMaybe ~> asParts)
            ~> CT.process (Proxy @"threadState") fullConfig
            ~> M.liftTick (mapping (D.singleton . Right))
        ]
 where
  repackCapabilityUsageSpanOrThreadStateSpan ::
    ABC GCSpan MutatorSpan ThreadStateSpan -> Either CapabilityUsageSpan ThreadStateSpan
  repackCapabilityUsageSpanOrThreadStateSpan = \case
    A i -> Left (Left i)
    B i -> Left (Right i)
    C i -> Right i

{- |
Internal helper.
Get the `Left` value, if any.
-}
leftToMaybe :: Either a b -> Maybe a
leftToMaybe = either Just (const Nothing)

{- |
Internal helper.
Get the `Right` value, if any.
-}
rightToMaybe :: Either a b -> Maybe b
rightToMaybe = either (const Nothing) Just

{- |
Internal helper.
Determine whether or not any thread events should be processed at all.
-}
shouldProcessThreadEvents :: FullConfig -> Bool
shouldProcessThreadEvents = shouldComputeThreadStateSpan

{- |
Internal helper.
Determine whether or not the capability usage spans should be computed.
-}
shouldComputeCapabilityUsageSpan :: FullConfig -> Bool
shouldComputeCapabilityUsageSpan fullConfig =
  C.processorEnabled (.metrics) (.capabilityUsage) fullConfig
    || C.processorEnabled (.metrics) (.productivity) fullConfig
    || C.processorEnabled (.traces) (.capabilityUsage) fullConfig

{- |
Internal helper.
Determine whether or not the thread state spans should be computed.
-}
shouldComputeThreadStateSpan :: FullConfig -> Bool
shouldComputeThreadStateSpan fullConfig =
  C.processorEnabled (.traces) (.threadState) fullConfig
    || shouldComputeCapabilityUsageSpan fullConfig
