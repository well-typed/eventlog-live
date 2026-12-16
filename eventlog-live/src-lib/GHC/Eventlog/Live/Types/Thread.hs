{- |
Module      : GHC.Eventlog.Live.Types.Thread
Description : Representation for GHC RTS thread IDs.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Types.Thread (
  ThreadId (..),
  fromThreadId,
) where

import Data.Word (Word64)
import GHC.Eventlog.Live.Types.Attribute (IsAttrValue)
import GHC.Stack.Profiler.Core qualified as GSP

{- |
A thread ID.

In the GHC RTS, all threads are assigned a `Word64` identifier.
However, thread IDs are posted to the eventlog as `Word32` values.

In @ghc-events@, the thread ID is received and represented as a `Word32` value.

In @ghc-stack-profiler@, the thread ID is retrieved and posted as a `Word64` value.
-}
newtype ThreadId = ThreadId
  { value :: Word64
  }
  deriving stock (Show, Eq, Ord)
  deriving newtype (IsAttrValue)

{- |
Get the thread ID from a @ghc-stack-profiler@ `ThreadId`.
-}
fromThreadId :: GSP.ThreadId -> ThreadId
fromThreadId (GSP.MkThreadId value) = ThreadId value
