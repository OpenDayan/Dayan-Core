#!/usr/bin/env bash

set -euo pipefail

ROOT_DIR="${CI_PROJECT_DIR:-$(pwd)}"
LOG_DIR="$ROOT_DIR/CI/logs"
TEST_RESULT_DIR="$ROOT_DIR/test-results/scalatest"

mkdir -p "$LOG_DIR" "$TEST_RESULT_DIR"
cd "$ROOT_DIR"

log() {
  printf '\n[%s] %s\n' "$(date -u +%FT%TZ)" "$*"
}

log "CI environment"
echo "ROOT_DIR=$ROOT_DIR"
echo "XDG_CACHE_HOME=${XDG_CACHE_HOME:-}"
echo "JAVA_HOME=${JAVA_HOME:-}"
echo "PATH=$PATH"

log "Tool versions"
java -version
./mill --version

log "Syncing repository submodules"
./scripts/update-submodules.py

log "Checking Mill test target"
./mill --no-server show test.testFramework | tee "$LOG_DIR/mill-test-framework.log"

log "Compiling Scala/Chisel tests"
./mill --no-server test.compile 2>&1 | tee "$LOG_DIR/test-compile.log"

log "Running Scala/Chisel tests"
# This repo exposes the ScalaTest entrypoint as `test`, not `test.test`.
# Arguments after `test` are forwarded to ScalaTest.
./mill --no-server test -oDF -u "$TEST_RESULT_DIR" 2>&1 | tee "$LOG_DIR/test-run.log"

log "Completed Scala/Chisel test pipeline"
