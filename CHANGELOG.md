# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [0.56] - 2026-12-15

### Changed

- Upgrade the bundled kernel to Shen 43.9.
- Precompile kernel overrides with shen-compose 0.4.0. Source releases
  still build without installing shen-compose.

### Fixed

- The REPL exits at end of input instead of printing `error: empty stream`
  forever. A program reading `(stinput)` still gets `-1` from `read-byte` and
  an "empty stream" error from `read`.

## [0.55] - 2026-11-19

### Changed

- Upgrade the bundled kernel to Shen 43.7. The standard library exposes the
  S43 exports, including `read-data` and `eval-data`, and `for N = 1 to ...`
  expands inside packages.

## [0.54] - 2026-11-06

### Fixed

- Raise a catchable error when an explicit `cond` has no matching clause.
  Reported by @pyrex41.
- Use guarded numeric equality for comparisons against numeric literals,
  preserving equality across exact and inexact representations.
  Reported by @pyrex41.
- Keep complex-number syntax as symbols in `intern`.
  Reported by @pyrex41.
- Preserve the condition when a kernel `trap-error` handler uses it.
- Install compiler dependencies before replacing the compiler in mutable
  bootstrap runtimes, and expose the binding probe to source-loaded compilers.

### Changed

- Upgrade the kernel to S43.4, including checked precompilation of stlib and
  extension signatures, shared currying-adapter initialization, and corrected
  factorisation of explicit conditions without a default clause.
- Emit Boolean checks directly and keep common equality tests outside the
  recursive worker. Preserve primitive redefinitions when specializing user code.
- Use the kernel's shared initializer expansion for precompiled currying
  adapters and static type declarations. Retain only the Scheme binding probe;
  mutable or shadowed registrations keep their dynamic lookup behavior.
- Use checked global and vector lookups for eligible user `trap-error` forms
  whose handlers ignore the condition. Preserve guarded handling for computed
  operands, ambiguous bindings, Scheme scopes, and compatible native units.

## [0.53] - 2026-11-05

### Added

- Native Linux ARM64 builds and release binaries, with CI coverage on ARM64.
  Precompile Scheme sources on Linux x64 so native builds can use the pinned
  x64 bootstrap executable's output.

### Changed

- Pin CI and release runners to Ubuntu 24.04 (x64 and ARM64), macOS 15, and
  Windows 2022, including Ubuntu 24.04 for bootstrap and release creation jobs.
- Upgrade the kernel to S43.2, including typechecker dereferencing improvements
  and portable Prolog variable handling in the type annotations extension.

### Fixed

- Preserve byte strings in binary `pr` output and `read-file-as-string`,
  matching the kernel's byte-based reader and writer without UTF-8 or newline
  conversion. Reported by @pyrex41.
- Convert Unicode command-line arguments to UTF-8 byte strings on entry and
  decode filenames at filesystem calls, including native builds and loads.
  Path-building helpers retain byte strings, avoiding repeated decoding.
  Reported by @pyrex41.
- Convert error messages between Shen UTF-8 bytes and Chez Unicode text.

## [0.52] - 2026-10-16

### Changed

- Upgrade the kernel to S43.1, including list-tail fixes in context macros and
  consolidated public symbol registration.
- Provide the public `char-stream?`, `read-unit-string`, and `write-string`
  hooks. Shen/Scheme retains byte-based I/O and reports unsupported character
  stream operations explicitly.
- Document checksum-verified bootstrap commands for source checkouts.

## [0.51] - 2026-10-15

### Added

- `_scm.last-error` and `_scm.debug-last-error` commands to inspect the original
  Chez exception, failing KLambda, generated Scheme, and raise continuation.
  Both commands work with type checking enabled.

### Changed

- Syntax errors now include the offending Scheme form, subform, and available
  source position.

### Fixed

- Quote abstract-vector literals in generated Scheme, fixing `invalid syntax`
  errors when datatype rules evaluate typechecker fresh-term placeholders, such
  as THORN planner assumptions.
- Preserve the original Chez exception through typechecker cleanup, retaining
  syntax details and the continuation for debugging.

## [0.50] - 2026-10-01

### Changed

- Updated kernel to S42.2, allowing namespace `externals` and `with-externals`
  to evaluate expressions that produce symbol lists.

## [0.49] - 2026-10-01

### Added

- Shen's experimental namespaces extension, initialized at startup for dynamic
  loading, CLI evaluation, and native file, module, and application compilation.
  Native objects preserve namespace external and internal symbol metadata.

### Changed

- Updated kernel to S42.1.
- Native source expansion now processes registered source-form containers before
  ordinary macros, including containers produced by macros. Native compilation
  restores the source-form handler registry on success and failure.

## [0.48] - 2026-09-28

### Fixed

- Enforce Shen's left-to-right evaluation order for function calls, list
  construction, and primitive operations, including intermediate curried
  applications. Previously, Chez Scheme could evaluate operands out of order.

## [0.47] - 2026-08-25

### Changed

- Updated kernel to S42.0.

## [0.46.1] - 2026-08-19

### Fixed

- Dictionary folding now follows Shen's argument order and curried callback
  convention; dictionary keys and values are returned as lists.
- `(os)` now reports Chez Scheme's current machine type.
- Native module source analysis now stages ordinary helper definitions at
  source boundaries without running initializers, including imported helper
  function values used by macros and programmable-pattern handlers.

## [0.46] - 2026-08-13

### Added

- Shen's programmable-pattern-matching extension, initialized at startup,
  including native AOT support for handlers used by later source files and
  dependent modules.
- Native AOT compilation for Shen source files and declared modules, including
  top-level `defprolog` and `package` forms and arbitrary top-level Shen
  expression effects.
- Versioned portable `shen.module` declarations with namespaced Shen/Scheme
  native-compilation settings.
- Compatible and sealed compilation modes, build profiles, dependency
  resolution, standalone app builds, and whole-program optimization support.
- Port-style and realistic benchmark suites comparing dynamic loading,
  compatible and sealed native compilation, and native app builds.
- Runnable native-compilation examples and a guide covering source files,
  packages, modules, applications, deployment, and embedding.

### Changed

- Updated kernel to S41.3.
- Compiler arity registrations are generated from compiled definitions instead
  of maintaining a parallel manual list.
- Relative `.shenmod` source paths are resolved from the descriptor rather than
  the process working directory. Portable module declarations require relative
  source paths and verify the names of required declarations. Module loading
  uses separate declaration and compiled-object roots.
- Native module compilation honors per-source `tc+` and `tc-` transitions and
  emits inline type metadata only for checked sources.
- Shen/Scheme now starts from the stock Chez boot files and loads a combined
  runtime and launcher object instead of generating a custom `shen.boot`.
  `SHEN_SCHEME_RUNTIME=petite` selects a compiler-free runtime that can still
  load precompiled native artifacts.

### Removed

- The generated `shen.boot` artifact and the `SHEN_SCHEME_BOOT` override.
  `SHEN_SCHEME_HOME` now selects a complete, internally consistent runtime
  artifact set.

## [0.45] - 2026-04-19

### Changed

- Updated kernel to S41.2.

## [0.44] - 2026-03-08

### Changed

- Now includes StLib

## [0.43] - 2026-03-01

### Changed

- Updated kernel to S41.0.

## [0.42] - 2026-01-19

### Changed

- Updated kernel to S40.1.

### Fixed

- Problems with `absolute`/`unabsolute`.

## [0.41] - 2026-01-02

### Changed

- Updated kernel to S40.
- Bumped default Chez version to 10.3.0.

### Removed

- MacOS x64 releases.

## [0.40] - 2025-05-13

### Changed

- Bumped default Chez version to 10.2.0.

## [0.39] - 2024-08-11

### Changed

- Updated kernel to S39.

### Fixed

- Binary releases for macOS on x64. Now two binaries for both x64 and arm64 are uploaded for macOS.

## [0.38] - 2024-06-02

### Changed

- The `cd` function is not overriden anymore. Now it behaves the same as in the official SBCL port. It doesn't use the underlying Chez `current-directory` function anymore, which means that FFI code should not depend on the current directory as seen by `cd` anymore.

## [0.37] - 2024-05-25

### Added

- Support for aarch64 and riscv64 architectures on Linux.

## [0.36] - 2024-05-21

### Changed

- Updated kernel to S38.3.

## [0.35] - 2024-05-12

### Changed

- Updated kernel to S38.2.
- Bumped default Chez version to 10.0.0.

## [0.34] - 2024-01-14

### Changed

- Updated kernel to S36.0.
- Bumped default Chez version to 9.6.4.

## [0.33] - 2023-08-19

### Changed

- Updated kernel to S34.5.

## [0.32] - 2023-07-02

### Fixed

- Fix `close` so that it returns an empty list as declared by the Shen kernel.

## [0.31] - 2023-07-02

### Changed

- Updated kernel to S34.4.

## [0.30] - 2023-04-02

### Changed

- Updated kernel to S34.3.

## [0.29] - 2022-12-10

### Changed

- Updated kernel to S34.2.

## [0.28] - 2022-11-27

### Changed

- Updated kernel to S34.1.

## [0.27.1] - 2022-10-09

### Changed

- Updated kernel to S33.1.2.
- Bumped default Chez version to 9.5.8.

## [0.27] - 2022-10-09

### Changed

- Updated kernel to S33.1.1.
- Improved compilation of factorized `defuns` that generates code as efficient as the pre-S-kernel version.

### Removed

- Special treatment of `scm.` prefixed functions was removed. The new `foreign` form must now be used.

## [0.26] - 2022-09-10

### Changed

- Updated kernel to S33.1
- Origin of raised exceptions is not shown anymore my default. This can be changed by setting `shen.*show-exceptions*` to `true`.

## [0.25.5] - 2022-09-06

### Fixed

- `pr` override now respects `*hush*`'s value.

## [0.25.4] - 2022-09-04

### Fixed

- `eval-kl` now correctly returns the name of the defined function when evaluating `defun` expressions.
- The exception raised by `abort` and `shen.string-match` is now recognized as an interactive error in the REPL and no exception message is displayed.

## [0.25.3] - 2022-07-31

### Changed

- Updated kernel to S32.3

## [0.25.2] - 2022-05-21

### Changed

- Updated kernel to S32.1

## [0.25.1] - 2022-03-06

### Changed

- Updated kernel to S32

## [0.25] - 2022-03-06

### Changed

- Updated for new S-series kernel (version S31)

## [0.24] - 2021-03-07

### Changed

- Updated for Shen 22.4.

## [0.23] - 2020-12-13

### Added

- Enabled `programmable-pattern-matching` extension.
- Non-string version of special `scm.` form.

### Changed

- Updated for Shen 22.3.
- Updated Chez dependency to 9.5.4.
- `if` branches with a known test result are optimized away.
- Faster equality check against literal numbers.
- Faster globals.
- Various other optimizations.

## [0.22] - 2019-10-01

### Changed

- Updated for Shen 22.1.
- Replace factorisation implementation with extension from kernel.

## [0.21] - 2019-09-26

### Added

- Integrated new `features` extension provided by the latest Shen kernel release.

### Changed

- Updated for Shen 22.0.
- Arguments to the shen-scheme binary have changed, and the launcher extension provided by the latest Shen kernel release is used, pass the `--help` argument to the executable to see the new format.

## [0.20] - 2019-09-23

### Added

- Added flag to allow disabling of pattern factorization.

### Changed

- Improve pattern factorization by only hoisting labels that get jumped to from more than one place.
- Improve pattern factorization by generating fewer `ifs` in cases where the conditions can be merged into a single `if` + `and`.
- Compile chains of `cons` calls that result in a properly formed list into a single `list` call.
- Multiple aesthetic changes to the Scheme code the compiler generates.

## [0.19] - 2019-09-22

### Added

- Implemented pattern matching optimization. Speedup goes from modest in simple patterns to huge in patterns that deconstruct larger structures.
- Added missing `*release*` variable.

### Changed

- Updated for Shen 21.2.
- Functions generated by compiling `defun` expressions are not wrapped in `begin` expressions anymore.

## [0.18] - 2019-09-02

### Added

- Add `shen-scheme.find-library` function that returns a path where libraries can be added.
- Add support for Scheme's `letrec` through the `scm.letrec` form.

### Changed

- Updated for Shen 21.1.
- Updated Chez dependency from 9.5 to 9.5.2.
- Don't flush ports after calling `write-byte` unless the port is stdout or stderr.
- Override `pr` with a better performing implementation.
- Override `vector` constructor with better performing implementation.
- Override `@p` tuple constructor with better performing implementation.
- Make `sysfunc?` return true for `scm.` prefixed symbols.
- Remove "whoami" dependency.
- Fix compilation of `let`. Was not working correctly in where the variable name showed up on the right-side.
- Compile `(thaw ...)` expressions to direct function calls.
- Use path relative to shen-scheme executable as home.

## [0.17] - 2018-02-17

### Added

- Add support for `(scm. "(literal scheme code)")` forms.
- Add `--eval <expression>` command-line option.

### Changed

- Updated for Shen 21.
- Reduce overhead of `trap-error` in most situations.
- Return numbers when calling `intern` with numeric strings.
- Optimise calls to `(intern "StringConstant")`.
- Fix dicts not working properly with some key value types.
- Fix `symbol?` override so that it behaves like the Shen Kernel version.

## [0.16] - 2018-01-13

### Changed

- Updated for Shen 20.1.
- Totally rewritten compiler in Shen.
- Swiched platform to Chez Scheme.

### Removed

- Dropped support for Gauche Scheme and Chibi Scheme.

[Unreleased]: https://github.com/tizoc/shen-scheme/compare/v0.56...HEAD
[0.56]: https://github.com/tizoc/shen-scheme/compare/v0.55...v0.56
[0.55]: https://github.com/tizoc/shen-scheme/compare/v0.54...v0.55
[0.54]: https://github.com/tizoc/shen-scheme/compare/v0.53...v0.54
[0.53]: https://github.com/tizoc/shen-scheme/compare/v0.52...v0.53
[0.52]: https://github.com/tizoc/shen-scheme/compare/v0.51...v0.52
[0.51]: https://github.com/tizoc/shen-scheme/compare/v0.50...v0.51
[0.50]: https://github.com/tizoc/shen-scheme/compare/v0.49...v0.50
[0.49]: https://github.com/tizoc/shen-scheme/compare/v0.48...v0.49
[0.48]: https://github.com/tizoc/shen-scheme/compare/v0.47...v0.48
[0.47]: https://github.com/tizoc/shen-scheme/compare/v0.46.1...v0.47
[0.46.1]: https://github.com/tizoc/shen-scheme/compare/v0.46...v0.46.1
[0.46]: https://github.com/tizoc/shen-scheme/compare/v0.45...v0.46
[0.45]: https://github.com/tizoc/shen-scheme/compare/v0.44...v0.45
[0.44]: https://github.com/tizoc/shen-scheme/compare/v0.43...v0.44
[0.43]: https://github.com/tizoc/shen-scheme/compare/v0.42...v0.43
[0.42]: https://github.com/tizoc/shen-scheme/compare/v0.41...v0.42
[0.41]: https://github.com/tizoc/shen-scheme/compare/v0.40...v0.41
[0.40]: https://github.com/tizoc/shen-scheme/compare/v0.39...v0.40
[0.39]: https://github.com/tizoc/shen-scheme/compare/v0.38...v0.39
[0.38]: https://github.com/tizoc/shen-scheme/compare/v0.37...v0.38
[0.37]: https://github.com/tizoc/shen-scheme/compare/v0.36...v0.37
[0.36]: https://github.com/tizoc/shen-scheme/compare/v0.35...v0.36
[0.35]: https://github.com/tizoc/shen-scheme/compare/v0.34...v0.35
[0.34]: https://github.com/tizoc/shen-scheme/compare/v0.33...v0.34
[0.33]: https://github.com/tizoc/shen-scheme/compare/v0.32...v0.33
[0.32]: https://github.com/tizoc/shen-scheme/compare/v0.31...v0.32
[0.31]: https://github.com/tizoc/shen-scheme/compare/v0.30...v0.31
[0.30]: https://github.com/tizoc/shen-scheme/compare/v0.29...v0.30
[0.29]: https://github.com/tizoc/shen-scheme/compare/v0.28...v0.29
[0.28]: https://github.com/tizoc/shen-scheme/compare/v0.27.1...v0.28
[0.27.1]: https://github.com/tizoc/shen-scheme/compare/v0.27...v0.27.1
[0.27]: https://github.com/tizoc/shen-scheme/compare/v0.26...v0.27
[0.26]: https://github.com/tizoc/shen-scheme/compare/v0.25.5...v0.26
[0.25.5]: https://github.com/tizoc/shen-scheme/compare/v0.25.4...v0.25.5
[0.25.4]: https://github.com/tizoc/shen-scheme/compare/v0.25.3...v0.25.4
[0.25.3]: https://github.com/tizoc/shen-scheme/compare/v0.25.2...v0.25.3
[0.25.2]: https://github.com/tizoc/shen-scheme/compare/v0.25.1...v0.25.2
[0.25.1]: https://github.com/tizoc/shen-scheme/compare/v0.25...v0.25.1
[0.25]: https://github.com/tizoc/shen-scheme/compare/v0.24...v0.25
[0.24]: https://github.com/tizoc/shen-scheme/compare/v0.23...v0.24
[0.23]: https://github.com/tizoc/shen-scheme/compare/0.22...v0.23
[0.22]: https://github.com/tizoc/shen-scheme/compare/0.21...0.22
[0.21]: https://github.com/tizoc/shen-scheme/compare/0.20...0.21
[0.20]: https://github.com/tizoc/shen-scheme/compare/0.19...0.20
[0.19]: https://github.com/tizoc/shen-scheme/compare/0.18...0.19
[0.18]: https://github.com/tizoc/shen-scheme/compare/0.17...0.18
[0.17]: https://github.com/tizoc/shen-scheme/compare/0.16...0.17
[0.16]: https://github.com/tizoc/shen-scheme/compare/chibi-shen-0.15...0.16
