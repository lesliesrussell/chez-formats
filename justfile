# chez-formats-sed.1
# Project task runner. Bare `just` lists recipes.

set shell := ["bash", "-euo", "pipefail", "-c"]

chez := env("CHEZ", "chez")
libdirs := "src:tests/lib:tests/shim"

# List available recipes
[default]
[private]
default:
    @just --list --unsorted

# Run the tests with chun (pass filters through, e.g. `just test csv`)
[group('verify')]
test *args:
    chun test {{ args }}

# Run the tests with plain Chez Scheme, no chun needed
[group('verify')]
test-chez *files:
    {{ chez }} --libdirs {{ libdirs }} --script tests/run.ss {{ if files == "" { "tests/*.test.ss" } else { files } }}

# Print parse times for the performance smoke tests
[group('verify')]
bench:
    BENCH=1 {{ chez }} --libdirs {{ libdirs }} --script tests/run.ss tests/perf.test.ss

# Everything CI runs
[group('verify')]
check: test-chez test

# Remove compiled objects (keeps installed dependencies)
[group('clean')]
clean:
    rm -rf .chun/obj build

# Remove compiled objects and chun's installed dependencies
[confirm('Delete .chun/ entirely?')]
[group('clean')]
clean-all: clean
    rm -rf .chun
