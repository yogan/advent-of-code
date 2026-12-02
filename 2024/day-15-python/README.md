# Advent of Code in Python

## Usage

```sh
./run.sh                   # run with input.txt as input
./run.sh FILENAME          # run with FILENAME as input
./run.sh [-s|--sample]     # run with all sample files listed in `expected`
./run.sh [-t|--test]       # run unit tests
./run.sh [-v|--visualize]  # pass visualize=True where aoc.py supports it
./test-ci.sh               # run tests, samples, and input
```

Use `fd | entr -cc ./run.sh [flags]` to run automatically on file changes.

The shared runner and scripts live in [`lib/python`](../../lib/python);
see `aoc_runner.py` for what `aoc.py` needs to provide.
