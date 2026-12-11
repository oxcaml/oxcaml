# Flambda 2 to js_of_ocaml IR translation pass

The `to_jsir` pass is responsible for translating the Flambda 2 IR to `js_of_ocaml`'s IR ([JSIR](../../../external/js_of_ocaml/compiler/lib/code.mli), compiled into
the compiler by [jsoo_imports/dune](jsoo_imports/dune)). This translation enables OCaml code compiled with Flambda 2 optimisations to be executed in JavaScript environments via `js_of_ocaml`, instead of compiling through bytecode. The entry point is [`To_jsir.unit`](to_jsir.mli).

## Usage

The pass is the code generator of `ocamlopt -target js_of_ocaml` and `ocamlopt -target wasm_of_ocaml` (see [`Jscomp`](../../../optcomp/jscomp.mli)), which work like regular `ocamlopt`:

```
ocamlopt -target js_of_ocaml -c foo.ml                               # foo.cmi foo.cmx-js foo.cmo-js
ocamlopt -target js_of_ocaml -a -o lib.cmxa-js foo.cmx-js stubs.js   # lib.cmxa-js lib.cma-js
ocamlopt -target js_of_ocaml -o prog.js lib.cmxa-js main.cmx-js      # or a.out.js without -o

ocamlopt -target wasm_of_ocaml -c foo.ml                                    # foo.cmi foo.cmx-wasm foo.cmo-wasm
ocamlopt -target wasm_of_ocaml -a -o lib.cmxa-wasm foo.cmx-wasm stubs.wat   # lib.cmxa-wasm lib.cma-wasm
ocamlopt -target wasm_of_ocaml -o prog.js lib.cmxa-wasm main.cmx-wasm       # prog.js prog.assets/
```

This compiles each unit to JavaScript (WebAssembly) separately, which is the fastest way to build. With `-link-jsir`, the JSIR of the units is linked into one program first, which `js_of_ocaml` optimises as a whole and compiles to a smaller executable (see [JSIR linking](#jsir-linking)):

```
ocamlopt -target js_of_ocaml -link-jsir -c foo.ml                              # foo.cmi foo.cmx-js foo.cm-jsir-js
ocamlopt -target js_of_ocaml -link-jsir -a -o lib.cmxa-js foo.cmx-js stubs.js  # lib.cmxa-js lib.cma-jsir-js
ocamlopt -target js_of_ocaml -link-jsir -o prog.js lib.cmxa-js main.cmx-js     # prog.js
```

| Native | js_of_ocaml | wasm_of_ocaml | Contents |
|--------|-------------|---------------|----------|
| `.cmx` / `.cmxa` | `.cmx-js` / `.cmxa-js` | `.cmx-wasm` / `.cmxa-wasm` | Flambda 2 export information |
| `.o` / `.a` | `.cmo-js` / `.cma-js` | `.cmo-wasm` / `.cma-wasm` | JavaScript or WebAssembly, produced by `compile` / `link -a` |
| `.s` | `.cm-jsir-js` | `.cm-jsir-wasm` | The JSIR of a unit, marshaled (the same format, recording the target); deleted unless `-S` is given. With `-link-jsir`, this is the object file of a unit instead of `.cmo-js` (`.cmo-wasm`), and `<exe>.cm-jsir-js` (`<exe>.cm-jsir-wasm`) is the JSIR of the linked program, deleted unless `-S` is given |
| | `.cma-jsir-js` | `.cma-jsir-wasm` | The JSIR of the units of a library (a marshaled list), which `-link-jsir` produces and reads instead of `.cma-js` (`.cma-wasm`) |
| startup file | `<exe>.runtime.js` | `<exe>.runtime.wasma` | The output of `build-runtime`; deleted unless `-dstartup` is given. Not produced with `-link-jsir` |
| C stubs | `.js` stubs | `.js`, `.wat`, `.wast` and `.wasm` stubs | Recorded in library files and passed to `build-runtime` when linking (to `compile` with `-link-jsir`) |
| executable | `prog.js` | `prog.js` and `prog.assets/` | The output of `link` (of `compile` with `-link-jsir`); the directory holds the WebAssembly code that `prog.js` loads |

The compiler runs the `js_of_ocaml` (`wasm_of_ocaml`) executable found in its `bin` directory, or in the `PATH`, unless the `OXCAML_JS_OF_OCAML` (`OXCAML_WASM_OF_OCAML`) environment variable is populated.
Every `wasm_of_ocaml` command is given `--enable=portable-int`, as we use 63-bit integers.
We can print JSIR with `-djsir`, and `-verbose` shows the `js_of_ocaml` commands.
C sources and objects and `-ccopt`/`-cclib` are ignored (with a warning under `-verbose`).

`-jsoo-effects` selects the implementation of effect handlers, passed as `--effects` to `compile` and `build-runtime`: `disabled`, `cps` or `double-translation` (the default) for `js_of_ocaml`, and `disabled`, `jspi` (the default) or `native` for `wasm_of_ocaml`. The compiler rejects `cps` for `wasm_of_ocaml`, as `wasm_of_ocaml` does not support the explicit closure constructs (`Code`, `Set_of_closures`, ...) with CPS effects (see [Known limitations](#known-limitations)).
Only `jspi` (and `disabled`, which uses the same runtime) has a precompiled `wasm_of_ocaml` runtime for 63-bit integers; with `native`, `build-runtime` compiles the runtime from its sources every time an executable is linked, which is slow.

Options passed in through `-jsoo-opt` are passed through to all `js_of_ocaml` commands. The flags `-jsoo-opt-compile`, `-jsoo-opt-archive`, `-jsoo-opt-runtime` and `-jsoo-opt-link` pass in arguments to one of them only: `js_of_ocaml compile` (for `-c`), `js_of_ocaml link -a` (for `-a`), `js_of_ocaml build-runtime` (the runtime and the stubs of an executable) and the `js_of_ocaml link` of an executable, respectively. They apply to the same `wasm_of_ocaml` commands. With `-link-jsir`, the only command is the `compile` of the whole program, so only `-jsoo-opt` and `-jsoo-opt-compile` have an effect. `OCAMLPARAM` accepts them as `jsoo-opt=`, `jsoo-opt-compile=`, etc., and also `target=` and `jsoo-effects=`.

## Debug information
With `-g`, the JSIR of a unit carries the debug information that `js_of_ocaml` otherwise reads from bytecode:
- debug events (source locations), at the start of functions, before calls (and after those that can return and are not tail calls), before raises, and before the registration of closure symbols;
- the names of the variables and functions of the source, which JSIR files record as `var_names` in [`Code.jsir_file`](../../../external/js_of_ocaml/compiler/lib/code.mli), and which the JSIR linker keeps.

The debug location of code inlined by Flambda 2 is the one it had in the function it comes from.
With `-jsir-inlined-frames`, we additionally record the call sites that the function was inlined through, as a single string.
For example, we might record `list.ml<-foo.ml:12:4<-bar.ml:40:2` for code of `list.ml` inlined at line 12, column 4 of `foo.ml`, itself inlined at line 40 of `bar.ml`.
This is a convention specific to JSIR, and as such normal debuggers will not be able to find such source files.

`-g` does not change the `js_of_ocaml` commands: what `js_of_ocaml` does with this information is chosen with `-jsoo-opt`, for example `--source-map`, `--pretty`, or `--debuginfo` (which puts the locations in comments in the generated JavaScript).

For source maps, pass `-jsoo-opt --source-map-inline`.
`--source-map` (a separate `.map` file) only works for the link of an executable, as `js_of_ocaml link` ignores source maps that are not inline in the files it is given. To get the source map of an executable in a separate file:

```
-jsoo-opt-compile --source-map-inline -jsoo-opt-archive --source-map-inline -jsoo-opt-runtime --source-map-inline -jsoo-opt-link --source-map
```

With `-link-jsir`, pass `-jsoo-opt-compile --source-map` when linking the executable instead.

## JSIR linking
By default, `js_of_ocaml compile` runs on each unit when it is compiled, and `js_of_ocaml link` links the results: units can be compiled in parallel and are only recompiled when they change, but `js_of_ocaml` cannot optimise across units, and symbols of other units are looked up at runtime.

`-link-jsir` trades link time for faster and smaller code, as `js_of_ocaml` does for bytecode executables: the executable only has the primitives of the runtime and of the stubs that the program uses, instead of all of them. It must be given consistently:
- when compiling a unit (`-c`), `js_of_ocaml` is not run: the object file is the JSIR of the unit (`.cm-jsir-js`, `.cm-jsir-wasm`);
- when creating a library (`-a`), the JSIR of its units is put in a `.cma-jsir-js` (`.cma-jsir-wasm`) file;
- when linking an executable, the JSIR of all its units is linked into the JSIR of one program by [`Jsir_linker`](jsir_linker.mli), which the compiler passes to `js_of_ocaml compile` with the stubs (`-jsoo-opt-compile` and `-jsoo-effects` now apply to this command). The JSIR file records that it is a whole program, which `js_of_ocaml` compiles to the executable as it does a bytecode executable: `build-runtime` and `link` are not run.

The units are linked in initialisation order, as determined by the compiler's linker (`Optlink`) from the `.cmx-js` and `.cmxa-js` files, so each unit comes after the units it imports.
The JSIR linker renumbers the variables and block addresses of each unit so that they are disjoint, and replaces the `Stop`s of the toplevel code of each unit (reachable from its entry block without entering closures) with a branch to the entry block of the next unit.

The JSIR of a unit refers to the symbols of other units through the runtime's symbol table: a unit binds `caml_get_symbol` (or `caml_get_global`, for a module block) to a fresh variable at the start of its entry block, and registers its own symbols with `caml_register_symbol` (`caml_register_global` for its module block) where they are defined.
JSIR files record these variables (`symbol_imports` and `symbol_exports` in [`Code.jsir_file`](../../../external/js_of_ocaml/compiler/lib/code.mli)), and the linker substitutes the importing unit's variable with the exporting unit's, deleting the `caml_get_symbol` binding.
The `caml_register_global` calls are deleted too unless `-linkall` is given (as `js_of_ocaml` does for bytecode executables), so that `js_of_ocaml` can remove the fields of module blocks that are not used.

For WebAssembly, code is linked the same way: each `External_code` variable is replaced with the variable of the matching `Code` exported by an earlier unit, the `External_code` binding is removed, and all `Code` exports are cleared so `wasm_of_ocaml` can drop unused code. Linking fails if no earlier unit exports the code.

A unit whose toplevel code never exits normally (it always raises) makes the units after it unreachable, and the linker leaves them out.

## Number representations
The JSIR produced for `-target js_of_ocaml` and `-target wasm_of_ocaml` differs in a few places, chosen by [`To_jsir_target`](to_jsir_target.mli).
For WebAssembly, we use wasm_of_ocaml's portable integer representation, where integers have the same widths as in native code: Flambda compiles for a 64-bit machine, and `Targetint` and `Targetnativeint` are 63 and 64 bits wide.

| Flambda kind       | JavaScript                                                                                                                                                                                       | WebAssembly                                            |
|--------------------|--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|--------------------------------------------------------|
| `Tagged_immediate` | Untagged 32-bit integer (via `Number`)                                                                                                                                                           | 63-bit integer: a value (`i31` or a boxed `i64`), or an `i64` in a local variable |
| `Naked_immediate`  | Untagged 32-bit integer (via `Number`)                                                                                                                                                           | 63-bit integer (`i64`)                                 |
| `Naked_int8`       | Untagged 32-bit integer (via `Number`), always kept sign-extended to 8 bits                                                                                                                      | 63-bit integer (`i64`), always kept sign-extended to 8 bits  |
| `Naked_int16`      | Untagged 32-bit integer (via `Number`), always kept sign-extended to 16 bits                                                                                                                     | 63-bit integer (`i64`), always kept sign-extended to 16 bits |
| `Naked_nativeint`  | Untagged 32-bit integer (via `Number`)                                                                                                                                                           | 64-bit integer (`i64`)                                 |
| `Naked_int32`      | Untagged 32-bit integer (via `Number`)                                                                                                                                                           | 32-bit integer (`i32`)                                 |
| `Naked_int64`      | Untagged 64-bit integer (via [`MlInt64`](https://github.com/oxcaml/js_of_ocaml/blob/master/runtime/js/int64.js) )                                                                                | 64-bit integer (`i64`)                                 |
| `Naked_float32`    | Untagged 64-bit float (via `Number`), where operations are performed in 64-bit precesion then [rounded down](https://github.com/oxcaml/js_of_ocaml/blob/master/runtime/js/float32.js) to the nearest 32-bit result | 32-bit float (`f32`)                                   |
| `Naked_float`      | Untagged 64-bit float (via `Number`)                                                                                                                                                             | 64-bit float (`f64`)                                   |

`Tag_immediate`, `Untag_immediate`, `Box_number` and `Unbox_number` are explicit primitives in JSIR (`%tag_immediate`, `%untag_immediate`, `%box_float`, `%unbox_float`, ...; see `Code.Number_conversion`).
In JavaScript, all integers are untagged and everything is represented as the `Number` type (with the exception of `Naked_int64`, which are just three `Number`s under the hood), so `js_of_ocaml` erases these primitives when it reads a JSIR file, replacing their results with their arguments.

### Kinds

For WebAssembly, the representation of a variable is given by its Flambda kind, as in native code, rather than inferred by `wasm_of_ocaml`.
JSIR files record the kinds of JSIR variables (`var_kinds` in [`Code.jsir_file`](../../../external/js_of_ocaml/compiler/lib/code.mli), see `Code.Kind`): those of the parameters of continuations and code, of the variables bound to primitives and to the results of calls, and of symbols. `Tagged_immediate` is the subkind of non-nullable values that are known to be integers.
`Code` and `External_code` also carry the kinds of the parameters and of the result of the code (from `Code_metadata.params_arity` and `result_arity`; several unarised results are returned in a block, which is a value).

`wasm_of_ocaml` reads the types of variables off this information (`Typing.from_flambda_kinds`) instead of running its type inference and unboxing pass (`Typing.f`, which is still used for bytecode):
- A variable of a naked kind is a WebAssembly `f64`, `f32`, `i32` or `i64`, and a variable of kind `Value` is a value. Where a naked number is used as a value (a block field, a value slot, an argument of a runtime primitive or of a closure...), it is boxed there, and a value which Flambda treats as a naked number (a field of a mixed block, the result of an external or of a closure) is unboxed where it is bound.
- A variable bound to an integer primitive or constant is an `i64` whether it is tagged or not. It is turned into a value (an `i31`, or a boxed `i64` when it does not fit) where it is used as one.
- A parameter (of a continuation or of code) of kind `Value` is a value, including when it has the `Tagged_immediate` subkind: `wasm_of_ocaml` then only knows that the value is an integer, and converts it to an `i64` where it is used as one. The subkind is not used to unbox the parameter: the kind is `Value`, and the values of some abstract immediate types are not integers in the WebAssembly runtime (the stacks of `Effect`, for instance). `Untag_immediate` accepts any value (the result is nonzero for a value that is not an integer), as native code applies it to pointers (`if (Obj.magic x : bool) then ...`).
- The WebAssembly function of a `Code` takes its parameters and returns its result in the representation of their kinds, in every compilation unit (`External_code` has the same kinds), so direct calls (`Apply_code`) pass naked numbers unboxed, including across units.
- Closures are always called with all arguments and the result as values (the uniform calling convention), as their callers and the runtime functions for partial and over applications do not know their code. When the code of a closure has a parameter or a result of a naked kind, `wasm_of_ocaml` puts a wrapper in the closure instead, which unboxes the arguments, calls the code (a tail call, unless the result is boxed) and boxes the result. This is the case for the code of a `float# -> float#` function, and for the code Flambda makes for the unboxed version of a function with `[@unboxable]` parameters or result (the closure of the boxed version calls code that Flambda already made box and unbox). A call of a closure whose result has a naked kind is not a tail call, as the result is unboxed after the call.

Variables without a kind (intermediate results of the translation, and variables that `js_of_ocaml` passes create) are values, or have the type of the primitive or constant they are bound to. `wasm_of_ocaml --disable flambda-kinds` goes back to inferring types, for comparison; all the units of a program, including the standard library, must then be compiled this way.

Beware - immediates are 32 bits in JavaScript, instead of 63 or 31!

Smallints (`Naked_int8` and `Naked_int16`) follow the same convention as bytecode and Cmm, where they are stored sign-extended.
This means that JavaScript stubs receive exactly the same values for `int8#`/`int16#` arguments as they do in bytecode, and must likewise return sign-extended values.
Conversions between smallints and other integers go through ints (e.g. `caml_int32_of_int`), which are identities in JavaScript.

## Void parameters
Flambda erases void parameters and arguments. Native code still counts them in the arity of closures and of generic applications, but the only arity that `js_of_ocaml` and `wasm_of_ocaml` know is the number of values passed.
So a parameter of a function (or an argument of a call to a closure) whose components are all void is passed as a placeholder (unit) in JSIR: otherwise, a partial application that stops before a void argument could not be told apart from a full one.
Parameters with a non-void component, such as `#(int * void)`, and the arguments of `external`s get no placeholder (see [External stub behaviour](#external-stub-behaviour)).

## Block indices
JSIR blocks have the same flattened and reordered layout as native blocks. However, these blocks
are represented as JavaScript arrays, and thus each (unarised) element always occupies one slot.
In particular, arrays are never packed, and so always occupy the same number of slots as their length.

We treat every slot as being 8 bytes wide. This means that the indexing behaviour differs
compared to native code: for example, accessing the second element of a packed `int32# array` will
require offset 4 in native code, but offset 8 in JSIR.

External pointers (block index accesses with a null base) are unsupported as in bytecode.
The JS runtime primitive `caml_check_idx_base` raises `Failure` when such an access is attempted.

## Effect handlers
The effects backend of `js_of_ocaml` (`--effects`) must be the same for every unit of a program (including the standard library) and for its runtime,
as `js_of_ocaml link` fails otherwise.
The backend can be chosen with `-jsoo-effects {disabled|cps|double-translation}` (`jsoo-effects=` in `OCAMLPARAM`), which the compiler passes to `js_of_ocaml compile` and `js_of_ocaml build-runtime`.
The default is `double-translation`, which is what the installed standard library is built with. Selecting another effects backend thus requires a standard
library built with the same backend.
This does not apply with `-link-jsir`: the JSIR of a unit does not depend on the effects backend, which is only chosen when linking, so the installed standard library can be used with any of them.
With `-jsoo-effects disabled`, performing an effect or installing a handler fails at runtime with `Failure "Effect handlers are not supported"`.

## Known limitations

### Unsupported Flambda features
The following are not yet supported in JSIR translation, and will raise an exception in the compiler when encountered:

1. SIMD/vector types: `vec128`, `vec256` and `vec512`

## External stub behaviour
For `external` declarations containing both bytecode and native names, the JSIR pass uses the **bytecode** name for most cases, and such JavaScript stubs are compatible with the existing `js_of_ocaml` stubs.
However, when **unboxed products** or **void** are involved (as arguments or return type), we instead use the **native** name. In this case, we use a slightly different convention to that of both existing JS/bytecode stubs and native C stubs:
- Suppose an `external` takes an unboxed product, e.g. `[#(int * int)]`. In bytecode, this is passed as a single argument, containing a pointer to a pair; however, in JSIR, this will be passed as two arguments, in the same way as for native compilation.
- If the return type for an external is a nested unboxed product such as `[#(#(int * int) * int)]`, bytecode stubs need to return a nested tuple, while JSIR stubs need to return a single flat (i.e. non-nested) tuple containing the unarised arguments. Unlike the parameter passing case above, this is different from native code compilation, where multiple return values are supported to some extent.
- A void argument of an `external` is passed as unit in bytecode; in JSIR, it is not passed at all, in the same way as for native compilation. The result of a stub that returns void is ignored.
- `[@untagged]` and `[@unboxed]` on externals are irrelevant for what JS stubs should look like, since there is no tagging in JSIR and naked integers look just like boxed ones.

An `external` declaration with a single name uses that name in every case, and the convention above still applies to it when unboxed products or void are involved: for example, the JSIR stub `foo` of `external f : void -> int = "foo"` takes no arguments.

## Optimisation hints
The bytecode compiler (from OCaml 5.6) records optimisation hints alongside the bytecode, which JSOO reads in `parse_bytecode.ml` and uses to specialise the generated code: on external calls (`Extern`), closures, array lengths (`Vectlength`) and block allocations (`mutability`).
The JSIR pass attaches the same hints, computed from Flambda instead (see [`Optimization_hint`](../../../external/js_of_ocaml/compiler/lib/optimization_hint.mli)):

| Hint | Attached to |
|------|-------------|
| `Vectlength` kind | `Array_length`: `Float` for flat float arrays, `Value` for every other array (an ordinary block in JSIR), `Generic` when Flambda does not know. |
| Closure hints | Every `Closure` (`Code` for WebAssembly), from the metadata of its code: the representation of its parameters and result (from the arities), its `inline` attribute (`Available_inline` is `Hint_inline`) and whether it is a functor. |
| `Hint_unsafe` | String, bytes and bigstring accesses of 16 bits or more (`String_or_bigstring_load`, `Bytes_or_bigstring_set`). Flambda inserts the bounds checks itself, so these accesses are always unsafe and call the unchecked runtime primitives (`caml_string_get16u`, ...), as `js_of_ocaml` does for bytecode accesses with this hint. Signed accesses load the unsigned value and sign-extend it. The runtime only provides the unchecked 16- and 64-bit bigstring accessors for OCaml >= 5.6, so those still call the checked ones. |
| `Hint_bigarray` | `Bigarray_load`, `Bigarray_set` and byte accesses to bigstrings (`caml_ba_get_raw_unsafe`, `caml_ba_set_raw_unsafe`), giving the kind and layout of the bigarray. |
| `Hint_int` | Comparisons of unboxed `int64`s, `int32`s and `nativeint`s. |
| `Hint_primitive` | Not emitted yet. Bytecode attaches it to the calls of externals whose native name differs from the bytecode one, with that name and the representations of its arguments and result. Flambda does not keep the native name right now, and JSOO does not use this hint yet, so we defer this until later. |
