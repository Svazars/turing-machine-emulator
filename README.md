# Turing machine emulator

Emulator of k-taped Turing machines.

Intended to be used as supplementary material to "Theory of programming" course in Novosibirsk State University (see [notes](https://github.com/Svazars/theory-of-programming-notes)).

## Quick start

- Ensure `java` is installed on your computer (e.g. `java -version` should print something)
- Download [latest stable release](https://github.com/Svazars/turing-machine-emulator/releases)
- Unzip release archive
- Read and run [samples](#samples)

## Samples

```sh
# see available parameters
java -jar turing-machine-emulator.jar --help

# HelloWorld_1d: writes "hello world" on a single tape
java -jar turing-machine-emulator.jar --program samples/HelloWorld_1d/hello.tur --input "#"

# HelloWorld_2d: writes "hello" and "world" on two tapes
java -jar turing-machine-emulator.jar --program samples/HelloWorld_2d/hello.tur --input "#|#"

# AnBn_1d: recognizes a^n b^n
java -jar turing-machine-emulator.jar --program samples/AnBn_1d/Recognizer.tur --test samples/AnBn_1d/Recognizer.test --max-transitions 100000
```

Now you could play around with other samples and start writing your own programs for Turing machines!

## How to build

```
podman run --rm -it \
       -v "$(pwd)":/app \
       -w /app \
       docker.io/sbtscala/scala-sbt:eclipse-temurin-25.0.5.1_2_2.x \
       sbt -batch "clean; compile; test"
```

For new release change version in `build.sbt` and invoke `./prepare-release.sh`.