#!/bin/sh -e

# Read the expected version:
EXPECT_VERSION="$(awk -F'=' '/^ajv=/{print$2}' ./scripts/dev-dependencies.txt)"

# Find ajv:
#
# 1. Use AJV if it is set.
# 3. Look for ajv.
# 4. Look for npm.
#
if [ "${AJV}" = "" ]; then
	if ! AJV="$(which "ajv")"; then
		if ! NPM="$(which "npm")"; then
			echo "Requires ajv-cli ${EXPECT_VERSION}; no version found"
			echo "To install, run:"
			echo
			echo "  npm install -g ajv-cli@${EXPECT_VERSION}"
			echo
			exit 1
		else
			AJV="${NPM} exec --package=ajv-cli@${EXPECT_VERSION} -- "
		fi
	fi
fi

echo "Lint default.yaml with config.schema.json and ajv version ${EXPECT_VERSION}"
echo
NODE_NO_WARNINGS=1 ${AJV} --spec=draft2020 -s eventlog-live/data/config.schema.json -d  eventlog-live/data/default.yaml
