#!/usr/bin/env bash

export XAUTHORITY="${HOME}/.Xauthority"
chromium --user-data-dir="${HOME}/snap/chromium/common/chromium-xquartz"
