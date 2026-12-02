{- |
Module      : GHC.Eventlog.Live.Options
Description : Command-line option parsers for eventlog machines.
Stability   : experimental
Portability : portable
-}
module GHC.Eventlog.Live.Options (
  eventlogSourceOptionsParser,
  eventlogSocketTimeoutSParser,
  eventlogSocketTimeoutExponentParser,
  heapProfBreakdownParser,
  eventlogLogFileParser,
  eventlogFlushIntervalSParser,
  eventlogFlushIntervalLeniencyParser,
  verbosityParser,
) where

import Control.Applicative (asum)
import GHC.Eventlog.Live.Source.Core (EventlogSocketAddr (..), EventlogSourceOptions (..))
import GHC.Eventlog.Live.Types.HeapProfBreakdown (heapProfBreakdownEitherReader)
import GHC.Eventlog.Live.Types.Severity (Severity (..), fromSeverityString)
import GHC.RTS.Events (HeapProfBreakdown (..))
import Options.Applicative qualified as O
import Options.Applicative.Help.Pretty qualified as OP

--------------------------------------------------------------------------------
-- Eventlog Source

{- |
Parser for the eventlog socket.
-}
eventlogSourceOptionsParser :: O.Parser EventlogSourceOptions
eventlogSourceOptionsParser =
  asum
    [ stdinParser
    , fileParser
    , socketParser
    ]
 where
  stdinParser =
    EventlogSourceOptionsStdin
      <$ O.flag'
        ()
        ( O.long "eventlog-stdin"
            <> O.help "Read the eventlog from stdin."
        )
  fileParser =
    EventlogSourceOptionsFile
      <$> O.strOption
        ( O.long "eventlog-file"
            <> O.metavar "FILE"
            <> O.help "Read the eventlog from a file."
        )
  socketParser =
    EventlogSourceOptionsSocket
      <$> asum
        [ socketUnixParser
        , socketInetParser
        ]
  socketUnixParser =
    EventlogSocketUnixAddr
      <$> O.strOption
        ( O.long "eventlog-socket"
            <> O.metavar "SOCKET"
            <> O.help "Read the eventlog from a Unix socket."
        )
  socketInetParser =
    EventlogSocketInetAddr
      <$> socketInetHostParser
      <*> socketInetPortParser

  socketInetHostParser =
    O.strOption
      ( O.long "eventlog-socket-host"
          <> O.metavar "HOST"
          <> O.help "Read the eventlog from a TCP/IP socket."
      )
  socketInetPortParser =
    O.strOption
      ( O.long "eventlog-socket-port"
          <> O.metavar "PORT"
          <> O.help "Read the eventlog from a TCP/IP socket."
      )

{- |
Parser for the intial timeout for exponential backoff.
-}
eventlogSocketTimeoutSParser :: O.Parser Double
eventlogSocketTimeoutSParser =
  O.option
    O.auto
    ( O.long "eventlog-socket-timeout"
        <> O.metavar "SECONDS"
        <> O.help "Eventlog socket connection retry timeout in seconds."
        <> O.value 1
    )

{- |
Parser for the exponent for exponential backoff.
-}
eventlogSocketTimeoutExponentParser :: O.Parser Double
eventlogSocketTimeoutExponentParser =
  O.option
    O.auto
    ( O.long "eventlog-socket-exponent"
        <> O.metavar "NUMBER"
        <> O.help "Eventlog socket connection retry timeout exponent."
        <> O.value 1
    )

--------------------------------------------------------------------------------
-- Heap Profile Breakdown

{- |
Parser for the heap profile breakdown.
-}
heapProfBreakdownParser :: O.Parser HeapProfBreakdown
heapProfBreakdownParser =
  O.option (O.eitherReader heapProfBreakdownEitherReader) . mconcat $
    [ O.short 'h'
    , O.metavar "Tcmdyrbi"
    , O.helpDoc . Just . OP.vcat . fmap OP.pretty $
        [ "Heap profile breakdown."
        , "Should match the option passed to the application."
        ]
    ]

--------------------------------------------------------------------------------
-- Eventlog Log File

{- |
Parser for the eventlog log file.
-}
eventlogLogFileParser :: O.Parser FilePath
eventlogLogFileParser =
  O.strOption
    ( O.long "eventlog-log-file"
        <> O.metavar "FILE"
        <> O.help "Use file to log binary eventlog data."
    )

--------------------------------------------------------------------------------
-- Batch Interval

{- |
Parser for the eventlog flush interval.
-}
eventlogFlushIntervalSParser :: O.Parser Double
eventlogFlushIntervalSParser =
  O.option O.auto . mconcat $
    [ O.long "eventlog-flush-interval"
    , O.metavar "SECONDS"
    , O.helpDoc . Just . OP.vcat . fmap OP.pretty $
        [ "Eventlog flush interval in seconds."
        , "Should match the option passed to the application."
        ]
    , O.value defaultEventlogFlushIntervalS
    ]

{- |
Internal helper.
The default interval in which the eventlog is flushed in seconds.
-}
defaultEventlogFlushIntervalS :: Double
defaultEventlogFlushIntervalS = 1

{- |
Parser for the eventlog flush interval leniency multiplier.
-}
eventlogFlushIntervalLeniencyParser :: O.Parser Double
eventlogFlushIntervalLeniencyParser =
  O.option O.auto . mconcat $
    [ O.long "eventlog-flush-interval-leniency"
    , O.metavar "MULTIPLIER"
    , O.helpDoc . Just . OP.vcat . fmap OP.pretty $
        [ "Multiplier for the --eventlog-flush-interval."
        , "Provides some leniency to avoid out-of-order events."
        ]
    , O.value defaultEventlogFlushIntervalLeniency
    ]

defaultEventlogFlushIntervalLeniency :: Double
defaultEventlogFlushIntervalLeniency = 1.5

--------------------------------------------------------------------------------
-- Verbosity

{- |
Parser for `Severity`
The default severity is `WARN`.
-}
verbosityParser :: O.Parser Severity
verbosityParser =
  O.option
    (O.maybeReader fromSeverityString)
    ( O.short 'v'
        <> O.long "verbosity"
        <> O.metavar "fatal|error|warning|info|debug|trace"
        <> O.help "The severity threshold for logging."
        <> O.value WARN
    )
