# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What is FiNeR?

FiNeR (Fortran INI ParseR and generator) is a pure Fortran 2003+ OOP library for reading and writing INI configuration files. It uses `file_ini` as the main user-facing type, backed by a hierarchy of `section` and `option` types.

## Build Systems

FiNeR supports three build systems. CMake and FoBiS need the third-party dependencies in `src/third_party/`, which are
fetched by FoBiS (they are **not** git submodules, and the directory is git-ignored):

```bash
fobis fetch              # fetch and build the dependencies
fobis fetch --no-build   # fetch only (enough for CMake)
```

### CMake (preferred for library use)
```bash
mkdir build && cd build
cmake ..
make
ctest          # run all tests
ctest -R <test_name>  # run a single test
```

### FoBiS.py (used by CI for coverage/docs)
```bash
fobis build --mode tests-gnu          # build tests with gfortran
fobis build --mode tests-gnu-debug    # debug build
fobis build --mode finer-static-gnu   # build static library
fobis rule --ex makecoverage          # build + run tests + gcov
fobis rule --ex makedoc               # build API documentation
```

After building tests with FoBiS.py, run them via:
```bash
./scripts/run_tests.sh   # runs all executables in ./exe/
```

### fpm
```bash
fpm build
fpm test                 # all tests, run from the project root
fpm test <test_name>     # a single test
```
fpm fetches its own dependencies from `fpm.toml`. The manifest is explicit and can drift from the tree:
- `auto-tests = false`: every new `src/tests/finer_test_*.f90` needs a `[[test]]` entry (CMake and FoBiS pick it up automatically);
- `fpm.toml`, `fobos` and `CMakeLists.txt` declare the same four dependencies (PENF, FACE, BeFoR64, StringiFor), each
  tracking its default branch (`branch = "master"` in `fpm.toml`, no `rev` pins): change one, change all three;
- `scripts/release.sh` bumps the `version` of `fpm.toml`.

## Code Architecture

The library exposes a single module `finer` (re-exporting from internal modules):

```
finer.f90               -- public API re-export module
finer_backend.f90       -- global constants: error codes, comment chars, separators
finer_option_t.F90      -- option type: one key=value pair
finer_section_t.f90     -- section type: named [section] containing option(:)
finer_file_ini_t.F90    -- file_ini type: top-level handler with sections(:)
```

**Dependency chain**: `finer_backend` → `finer_option_t` → `finer_section_t` → `finer_file_ini_t` → `finer`

**Third-party dependencies** (fetched by `fobis fetch` into `src/third_party/`):
- **PENF** — portable numeric format kinds (`I4P`, `R8P`, etc.)
- **StringiFor** — `string` type used throughout for string operations
- **FACE** — Fortran ANSI color escape codes
- **BeFoR64** — base64 encoding

## INI Format Details

- Comments: lines starting with `!`, `;`, or `#`
- Inline comments: delimited by `;`
- Default option separator: `=`
- Multi-line option values: continuation lines have no `=` (they get joined to the previous option)
- Sections: `[section-name]`
- Options before the first section header go into the global section: empty name (`section_name=''`), always stored
  first, saved/printed without a header

## Error Codes (from `finer_backend`)

| Constant | Value | Meaning |
|---|---|---|
| `ERR_OPTION_NAME` | 1 | bad option name |
| `ERR_OPTION_VALS` | 2 | bad option values |
| `ERR_OPTION` | 3 | generic option error |
| `ERR_SECTION_NAME` | 4 | bad section name |
| `ERR_SECTION_OPTIONS` | 5 | bad section options |
| `ERR_SECTION` | 6 | generic section error |
| `ERR_SOURCE_MISSING` | 7 | no source provided to load, or no file name to save |

## Key API (`file_ini` type)

```fortran
use finer, only: file_ini
type(file_ini) :: fini

call fini%load(filename='foo.ini')        ! load from file
call fini%load(source=string_source)      ! load from string
call fini%get(section_name=, option_name=, val=, error=, default=)
call fini%get_string(section_name=, option_name=, val=, error=, default=)  ! val: character(len=:), allocatable
call fini%add(section_name=)                             ! add section
call fini%add(section_name=, option_name=, val=)         ! add/update option
call fini%save(filename=)                 ! save to file
call fini%print(unit=)                    ! pretty-print
call fini%has_section(section_name=)      ! logical inquiry
call fini%has_option(section_name=, option_name=)
```

`val` in `get`/`add` is unlimited polymorphic — pass integer, real, complex (Fortran notation `(re,im)`), logical or character. Array overloads accept `val(:)` with optional `delimiter`.

On any `get` failure (missing section/option, value not convertible to the type of `val`, unsupported type, array too small) `error` is non-zero and `val` is left unchanged, or set to `default` if passed. `get_string` (re)allocates `val`, so it needs no pre-allocation; it cannot be part of the `get` generic because it would be ambiguous with the `class(*)` specific.

## Tests

Test sources are in `src/tests/`. Each test prints `"Are all tests passed? T"` on success. The CMake test system registers each `finer_test_*.f90` as a separate CTest.

The `.F90` extension (uppercase) indicates files that use C preprocessor directives (e.g., `#ifndef __GFORTRAN__` in `finer_file_ini_t.F90` to work around gfortran/ifort differences with `stringifor`).

## CI

Every workflow is a thin caller of a reusable workflow of `szaghi/fortran-toolchains` pinned at `@v1` (repo
`~/fortran/fortran-toolchains`), rendered by `fobis scaffold sync` from the `fobos` `[scaffold]` section:
`toolchain = linux-gnu` (the `gnu-16.2` image: gfortran 16.2, Open MPI 5.0.11, FoBiS, formal) runs `ci.yml` (tests,
coverage), `docs.yml`, `fpm.yml` (`fpm = true`: `fpm build` and `fpm test`) and `docs-examples.yml`
(`docs_examples = docs/examples`: `scripts/docs_examples.sh` must leave that directory unchanged). `release.yml`
publishes the tag's release, then `install.yml` installs it on a fresh runner with make, CMake, FoBiS and fpm.
CMake reads the version from `VERSION`, which `scripts/release.sh` updates (never write it into `project()`).

Minimum gfortran is 14.3: 13.3 and 14.2 (tested) miscompile `class(*)` character arrays (`set_a_option` writes `p1 1p p2` for
`['p1','p2','p3']`). Compiler bug, fixed upstream: deliberately NOT worked around in the code (owner's decision,
2026-11-12); the supported compilers are stated in `docs/guide/installation.md`.

## Documentation

VitePress site in `docs/` (`npm run docs:build` from `docs/`; it first runs `formal` to regenerate `docs/api/`).
Structure, as FoXy: *Start here* (`guide/index`, `installation`), *Tutorial* (`manual/index`, `manual/tutorial/01..08`,
one program `heat` built chapter by chapter), *Cookbook* (`manual/cookbook.md`), *Reference* (`guide/features`, `syntax`,
`files`, `reading`, `writing`, `exploring`, `errors`, `api-reference`), *Project*.

Every code sample is a program in `docs/examples/src/*.f90`, never pasted into a page: `bash scripts/docs_examples.sh`
(ported from FoXy; builds `finer-static-gnu` into `static/`) builds and runs them and regenerates `docs/examples/snippets`,
`output` (`*.ansi`) and `images` (terminal casts, `scripts/ansi2svg.py`). Markers: `!run ID CMD`, `!region NAME` ...
`!endregion NAME`, `!as NAME`, `!image ID`, `!cast NAME ID...`. Pages include them with `<<< @/examples/snippets/X.f90` and
`<<< @/examples/output/ID.ansi{ansi}`. Outputs must not depend on the compiler (explicit formats; no `stop` codes, which
print compiler-specific text). The `docs-examples` workflow reruns the script (gfortran 16.2, toolchain image) and fails if the committed
files differ: rerun it and commit its outputs after any change to the examples or to the library behaviour they show.
Diagrams: `python3 scripts/docs_diagrams.py` writes `docs/diagrams/*.svg`, inlined with `<!--@include: -->`, coloured and
animated by the `.finer-diagram` rules of `custom.css` (CSS animations, off under `prefers-reduced-motion`).
Identity: Sumi family, the *Kakko* mark (the section bracket `[ · ]`) in the *Aizome* palette (indigo ink on washi,
pale indigo on night). Assets in `docs/public/` (`logo`, the full mark of the hero and the README; `logo-nav`, the
navbar mark; `favicon*`; `icons/<name>{,-dark}.svg`: the 6 home features plus `get`, `add`, `lines`, `semi` for guide
pages); `docs/public/gallery/` holds the home gallery, rendered by `scripts/gallery.sh`; the palette is the token
block at the top of `docs/.vitepress/theme/custom.css`.
The SVGs are generated geometry: never hand-edit them. The generator is not in this
repository; it ships in the `source/` folder of the identity kit (`finer-identity.zip`).
