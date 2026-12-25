#!/usr/bin/env bash
# Task 1 of the commit log's plan (GH #10077): its two suites.
cd "$(dirname "$0")/.." || exit 2
tests/run-suite.sh crc32c-suite || exit 1
tests/run-suite.sh posix-suite || exit 1
