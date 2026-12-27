# oslo

> **Note:** This is not the original repository where development of this project was done. It is a copy of the code published here for sharing; the original development history lives elsewhere.

A Scheme compiler targeting Linux x86-64, written in Gambit Scheme.

## Features

- Compiles a Scheme subset to x86-64 assembly.
- Proper tail-call optimization.
- Macro system (`define-macro`); `cond`, `and`, `or`, `begin`, `delay`, `define`, `let*` and `letrec` are implemented as macros in `src/lib.scm`.
- Stop-and-copy garbage collector, written in C (`src/gc/gc.c`). The heap size (`heap-size`) is set in `src/runtime.scm`.
- Interactive REPL built on `$eval`.

## Architecture

- `bin/core-comp`: reads Scheme source on `stdin` and writes assembly on `stdout`. The standard library (`lib.scm`) and `init.scm` are built in. On a non-zero exit code, the output is an error message.
- `bin/oslo`: shell script that calls `core-comp`, then `gcc` to assemble and link the result with `mmap.s` and the GC (`gc.s`).

## Requirements

- Linux x86-64
- Gambit Scheme (`gsc`)
- `gcc`
- `make`

## Build

```bash
make
```

This builds `bin/core-comp` and generates `bin/oslo`.

To build the REPL (output in `bin/`):

```bash
make repl
```

To clean up:

```bash
make clean
```

## Usage

Compile a Scheme program into an executable:

```bash
./bin/oslo program.scm
./program
```

Get the assembly only:

```bash
./bin/core-comp < program.scm > program.s
```

## Tests

```bash
make ut        # all tests
make gc-ut     # garbage collector tests
make repl-ut   # REPL tests
```

Expected results are given in the `.scm` test files as comments starting with `;`.
