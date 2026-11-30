[![Compile and run tests](https://github.com/alessandrocandolini/advent-of-code2026/actions/workflows/ci.yml/badge.svg)](https://github.com/alessandrocandolini/advent-of-code2026/actions/workflows/ci.yml) [![codecov](https://codecov.io/gh/alessandrocandolini/advent-of-code2026/graph/badge.svg?token=rh1YPyVrm0)](https://codecov.io/gh/alessandrocandolini/advent-of-code2026) [![Completion Status](https://img.shields.io/endpoint?url=https://raw.githubusercontent.com/alessandrocandolini/advent-of-code2026/main/.github/badges/completion.json)](https://adventofcode.com/2026)

# advent-of-code2026

## How to build and run locally

The project uses the [Haskell tool stack](https://docs.haskellstack.org/en/stable/README/). The recommended way to install stack is by using [ghcup](https://www.haskell.org/ghcup/).
It's also possible to use [the nix package manager](https://nixos.org/), but this project does not provide a nix configuration file.

Assuming `stack` is installed in the system, to **build** the project use
```
stack build
```
To **build and run the tests**, run
```
stack test
```
or equivalently
```
stack build --test
```
For **faster feedback loop** during development, it's possible to run tests continuously on every file change:
```
stack test --fast --file-watch
```
To run tests with **test coverage** instrumentation,
```
stack test --coverage
```
which generates a textual and HTML report. Tests are run in the CI and test coverage reports are automatically uploaded to codecov.

To **run the executable via stack**,
```
stack exec advent-of-code2026
```
or passing arguments
```
stack exec advent-of-code2026 -- solve -d <day> -f <filename>
```

To copy the executable to the project root and run it as `./advent-of-code2026`,
```
stack build --copy-bins --local-bin-path .
./advent-of-code2026
```

To **install** the executable under `~/.local/bin`,
```
stack install
```
and the executable can be run with `advent-of-code2026` or passing arguments like
```
advent-of-code2026 solve -d 1 -f input
```
assuming `~/.local/bin` is in the `$PATH` variable.

To get more insights into runtime performance, it's possible to extract information from the Haskell RTS:
```
advent-of-code2026 solve -d <day> -f <filename> +RTS -s -N1
```

For example, for day 1:
```
advent-of-code2026 solve -d 1 -f input +RTS -s -N1
```

From standard input:
```
advent-of-code2026 solve -d 1 --with-input +RTS -s -N1 < input
```

From `pbpaste` on macOS:
```
advent-of-code2026 solve -d 1 --with-input +RTS -s -N1 < <(pbpaste)
```

To run a version of **ghci** compatible with the resolver
```
stack ghci
```
For more information about how to use `stack`, refer to the [official docs](https://docs.haskellstack.org/en/stable/).

## Benchmarks

Run the placeholder Criterion benchmark:
```
stack bench
```
Replace the example in `benchmarks/Main.hs` with benchmarks for your puzzle solutions.

## Available commands

Thanks to [optparse-applicative](https://hackage.haskell.org/package/optparse-applicative), the CLI automatically generates documentation from code. It's recommended to use the generated helper to explore all the options. However, a summary is provided here of the most relevant options.

### Solve puzzles

From **file**:
```
advent-of-code2026 solve -d 1 -f input
```

From **standard input**:
```
advent-of-code2026 solve -d 1 --with-input < input
```
or
```
cat input | advent-of-code2026 solve -d 1 --with-input
```

From **pbpaste** on macOS:
```
advent-of-code2026 solve -d 1 --with-input < <(pbpaste)
```

Pass `-v` or `--verbose` before the command to enable verbose output:
```
advent-of-code2026 -v solve -d 1 -f input
```
The flag is passed to each day's `program`; the starter solutions print the same result in either mode until you add diagnostic output.

### Retrieve stats

The year is required:
```
export AOC_SESSION=<insert the cookie value>
advent-of-code2026 stats -y <year>
advent-of-code2026 stats -y <year> --json
```
