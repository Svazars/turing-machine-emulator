#!/bin/bash

set -euxo pipefail

VERSION=$(sed -n 's|^ThisBuild / version := "\(.*\)"$|\1|p' build.sbt)
[ -n "$VERSION" ] || { echo "Could not parse version from build.sbt" >&2; exit 1; }

echo "VERSION=$VERSION"

# Build and test from a clean state so that the packaged jar is never stale
# and never coverage-instrumented.
sbt -batch "clean; compile; test; assembly"

export TARGET_DIR=turing-machine-emulator-$VERSION
rm -rf $TARGET_DIR
mkdir $TARGET_DIR
cp ./target/out/jvm/scala-3.10.1/turing-machine-emulator/turing-machine-emulator-assembly-$VERSION.jar $TARGET_DIR/turing-machine-emulator.jar
cp -r samples $TARGET_DIR/samples

cd $TARGET_DIR
zip -r turing-machine-emulator-$VERSION.zip *
