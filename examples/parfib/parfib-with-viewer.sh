#!/bin/sh -e

# Get the script directory
DIR=$(CDPATH='' cd -- "$(dirname -- "$0")" && pwd -P)

# Include helper functions
. "${DIR}/../../scripts/functions.sh"

# Eventlog Socket Configuration
export GHC_EVENTLOG_UNIX_PATH="/tmp/parfib_eventlog.sock"
export GHC_EVENTLOG_WAIT="true"

# Configure OpenTelemetry exporter
export OTEL_LOG_LEVEL="debug"
export OTEL_SERVICE_NAME="parfib"
export OTEL_RESOURCE_ATTRIBUTES="service.instance.id=$(uuidgen)"

# Build parfib
PARFIB_BIN=$(cabal_list_bin parfib --constraint=eventlog-socket+control)

# Build eventlog-live
EVENTLOG_LIVE_BIN=$(cabal_list_bin eventlog-live -f+control)

# Create the temporary directory
TMPDIR=$(mktemp -d) || exit
trap 'rm -rf "$TMPDIR"' EXIT INT TERM HUP

# Create the screen pipe for parfib
PARFIB_SCREEN_FIFO="$TMPDIR/parfib-screen.fifo"
mkfifo "$PARFIB_SCREEN_FIFO" || exit

# Create the screen pipe for eventlog-live
EVENTLOG_LIVE_SCREEN_FIFO=$TMPDIR/eventlog-live-screen.fifo
mkfifo "$EVENTLOG_LIVE_SCREEN_FIFO" || exit

# Create the command to start parfib
# shellcheck disable=SC2089
PARFIB_CMD="
echo 'Start parfib' && \
	${PARFIB_BIN} \
		+RTS \
		-N2 \
		-l \
		-hT \
		--eventlog-flush-interval=1 \
		-RTS
"

# Create the command to start eventlog-live
# shellcheck disable=SC2089
EVENTLOG_LIVE_CMD="
echo 'Start eventlog-live (for parfib)' && \
	${EVENTLOG_LIVE_BIN} \
		--config='$DIR/eventlog-live.yaml' \
		--eventlog-socket '$GHC_EVENTLOG_UNIX_PATH' \
	    -hT \
		--eventlog-flush-interval=1 \
		--no-otel-exporter \
		--viewer \
		--control \
		--server-cors-ignore-failure \
"

# Create the screen conf file
SCREEN_CONF="$TMPDIR/screen.conf"
cat > "$SCREEN_CONF" << 'EOF' || exit
split
split -v
focus right
screen -t 'parfib/stderr' sh -c 'tty > "$PARFIB_SCREEN_FIFO"; read done < "$PARFIB_SCREEN_FIFO"'
focus left
screen -t 'parfib/stdout' sh -c 'trap "screen -X quit" INT; read tty < "$PARFIB_SCREEN_FIFO"; eval "$PARFIB_CMD" 2> "$tty"; echo "[Command exited with status $?, press enter to exit]"; read prompt; echo done > "$PARFIB_SCREEN_FIFO"'
focus down
split -v
focus right
screen -t 'eventlog-live/stderr' sh -c 'tty > "$EVENTLOG_LIVE_SCREEN_FIFO"; read done < "$EVENTLOG_LIVE_SCREEN_FIFO"'
focus left
screen -t 'eventlog-live/stdout' sh -c 'trap "screen -X quit" INT; read tty < "$EVENTLOG_LIVE_SCREEN_FIFO"; eval "$EVENTLOG_LIVE_CMD" 2> "$tty"; echo "[Command exited with status $?, press enter to exit]"; read prompt; echo done > "$EVENTLOG_LIVE_FOR_PARFIB_SCREEN_FIFO"'
EOF

# Start screen
# shellcheck disable=SC2090
export \
	PARFIB_SCREEN_FIFO \
	PARFIB_CMD \
	EVENTLOG_LIVE_SCREEN_FIFO \
	EVENTLOG_LIVE_CMD
screen -mc "$SCREEN_CONF"
