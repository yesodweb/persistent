#!/usr/bin/env bash
# Retry dependency fetches from GitHub and Hackage, never builds or tests.
set -eu

for delay in 5 15 45; do
    "$@" && exit 0
    echo "::warning::Dependency download failed. Retrying in $delay seconds."
    sleep "$delay"
done

exec "$@"
