# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

# OxCaml LLVMIZE Test Suite

This directory contains tests for the LLVM backend (llvmize) in the OxCaml compiler. The tests verify that OCaml programs compiled with the LLVM backend produce correct output.

## Prerequisites

These tests require a custom LLVM build with OxCaml support (the `llvmize-oxcaml-v2` branch of github.com/ocaml-flambda/llvm-project). The bin directory of this build (with `opt`, `llc` and `llvm-mc`) must be provided via the `OXCAML_LLVM_BIN_DIR` environment variable when running tests.

```bash
export OXCAML_LLVM_BIN_DIR=/path/to/custom/llvm/bin
```

## Architecture

**Test Components:**
- `name.ml` - OCaml source files to compile with LLVM backend
- `name_main.ml` - Main entry points that use the compiled modules
- `name_data.ml` / `name_lib.ml` - Supporting modules with data/definitions, compiled natively or with LLVM
- `name.output` - Expected program output
- `name_stub.c` / `name_defn.c` - C stubs for foreign function tests
- `gen/gen_dune.ml` - Generates dune rules for all tests

Related cases share a test, with a submodule each in `name.ml` and `name_main.ml`, and a `== case` line before the output of each case.

**Build System:**
- `dune.inc` - Auto-generated from `gen/gen_dune.ml`, contains test rules
- Tests compile with `-experimental-llvm-backend -llvm-path ${OXCAML_LLVM_BIN_DIR} -enable-poll-insertion -llvm-verify-safepoints` (`-llvm-verify-safepoints` checks the output of LLVM's GC rewriting pass)
- Foreign C stubs compiled with the C compiler of the build (`%{cc}`)

## Commands

```bash
# Run all LLVMIZE tests from repository root
# Note: Individual tests cannot be run separately - all LLVMIZE tests run together
make runtest-llvmize

# Regenerate dune.inc after modifying gen/gen_dune.ml
# This happens automatically when running make runtest-llvmize
make runtest-llvmize
make promote

# Update expected output after verifying changes
make runtest-llvmize
make promote
```


## Important Restrictions

**NEVER manually build or run individual components:**
- Do NOT run `dune build oxcaml/tests/backend/llvmize/dune.inc.gen`
- Do NOT run `dune build oxcaml/tests/backend/llvmize/gen/gen_dune.exe`
- Do NOT execute test executables directly (e.g., `./name.exe`)
- Do NOT run LLVM or CLANG commands manually on test executables

**All operations must go through `make runtest-llvmize`** - this ensures proper build dependencies, environment setup, and test orchestration. The make target handles the build and test pipeline correctly.


## Test Patterns

### Test with a Main Module
```ocaml
(* const_val.ml *)
let x = 37

(* const_val_main.ml *)
let () = print_int Const_val.x; print_newline ()
```

### Test with Data Dependencies
Tests with separate data modules:
```ocaml
(* gcd.ml - compiled with LLVM *)
let rec gcd a b = ...

(* gcd_data.ml - compiled normally *)
let test_data = [(12, 8); (35, 14)]

(* gcd_main.ml - compiled normally *)
let () = List.iter test_gcd Gcd_data.test_data
```

### Test with C Stubs
Tests with foreign C functions:
```ocaml
(* extcalls.ml - compiled with LLVM *)
external my_function : int -> int = "stub_function"

(* extcalls_defn.c - compiled with the C compiler of the build *)
value stub_function(value x) { ... }
```

## Adding New Tests

Add a case to an existing test (below) when it fits, as a submodule with a comment saying what it checks. Otherwise:

1. Create test files following naming conventions:
   - `name.ml` - Main module for LLVM compilation
   - `name_main.ml` - Entry point (if test should execute)
   - `name.output` - Expected stdout (if test executes)

2. Add test to `gen/gen_dune.ml`:
   ```ocaml
   print_test_with_main "name";
   ```

3. Create empty output files:
   ```bash
   touch name.output
   ```

4. Regenerate dune.inc and run tests:
   ```bash
   export OXCAML_LLVM_BIN_DIR=/path/to/custom/llvm/bin
   # First run: regenerates and promotes the dune.inc file
   make runtest-llvmize
   make promote
   # Second run: runs the actual tests and promotes the test output
   make runtest-llvmize
   make promote
   ```

## Test Writing Patterns

**Preventing Optimization:**
- Use `[@inline never] [@local never]` to ensure functions aren't optimized away
- Keep test functions simple

## Important Notes

- Tests require AMD64 architecture
- OXCAML_LLVM_BIN_DIR environment variable must be set
- Tests run with `-O3 -g`, except those that override the flags in `gen/gen_dune.ml` (e.g. `tailcall_self` and `reraise_const`)
- Poll insertion is enabled (`-enable-poll-insertion`), even if the compiler is configured without it

## Test Categories

**Basic Operations:**
- `const_val` - Integer constants
- `float_ops` - Floating point operations
- `int_ops` - Integer operations with C stubs

**Control Flow:**
- `gcd` - Recursive functions
- `switch` - Pattern matching
- `csel` - Conditional selection
- `tailcall` - Tail call optimization
- `cold` - Cold functions

**Data Structures:**
- `array_rev` - Array operations
- `alloc` - Allocation and boxing
- `data_decl` - Data declarations

**Function Calls:**
- `indirect_call` - Indirect/higher-order functions
- `stack_args` - Arguments and parameters on the stack, in calls between LLVM and native code in both directions
- `multi_ret` - Multiple return values
- `extcalls` - External C calls
- `nontail` - Calls that LLVM must not turn into tail calls
- `tailcall_self` - Self tail calls with differently typed registers (`-Oclassic`)
- `startup_apply` - Linking with `-experimental-llvm-backend`, with startup files compiled natively
- `module_quote'` - Module names that need escaping

**Garbage Collection:**
- `gc_roots` - Values that the GC must find and relocate across calls that collect (derived pointers, vectors, XMM registers, combined allocations, raw integers, arguments of calls)
- `migrate` - Fibers resumed by another domain

**Primitives:**
- `prims` - Primitives and noalloc external calls
- `afl` - `-afl-instrument`

**Exception Handling:**
- `exn` - Exception raising and handling across LLVM and native code (`exn_part2.ml` is compiled with LLVM), with the GC, the allocation pointer and the domain state
- `reraise_const` - Reraising a constant exception

## Debugging Test Failures

When tests fail, the diff shows expected vs actual output:

```bash
# View execution output
cat _build/default/oxcaml/tests/backend/llvmize/name.output.corrected
```

Common issues:
- Missing OXCAML_LLVM_BIN_DIR environment variable
