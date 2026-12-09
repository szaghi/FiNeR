---
layout: home

hero:
  name: FiNeR
  text: Read, edit and write INI configuration files from modern Fortran, with typed values
  tagline: "Fortran INI ParseR and generator: One type, file_ini, loads an INI file or string, reads its options as integers, reals, complex numbers, logicals or strings, scalars or lists, edits them and saves the result: pure Fortran 2003+, every failure reported."
  image:
    light: /logo.svg
    dark: /logo-dark.svg
    alt: FiNeR (Fortran INI ParseR and generator), the Kakko mark, a section bracket brushed in indigo
  actions:
    - theme: brand
      text: Quick start
      link: /guide/
    - theme: alt
      text: Tutorial
      link: /manual/
    - theme: alt
      text: Cookbook
      link: /manual/cookbook
    - theme: alt
      text: Reference
      link: /guide/features
    - theme: alt
      text: API
      link: /api/
    - theme: alt
      text: View on GitHub
      link: https://github.com/szaghi/FiNeR

features:
  - icon:
      light: /icons/parsing.svg
      dark: /icons/parsing-dark.svg
      width: 44
      height: 44
    title: Load files and strings
    details: Sections, the global section, three comment styles, inline comments, values on several lines, a custom separator, Windows line endings.
    link: /guide/syntax
    linkText: The INI syntax
  - icon:
      light: /icons/get.svg
      dark: /icons/get-dark.svg
      width: 44
      height: 44
    title: Typed values
    details: One get for integers, reals (quad precision included), complex numbers, logicals and strings, scalars or lists, with defaults.
    link: /guide/reading
    linkText: Reading values
  - icon:
      light: /icons/generation.svg
      dark: /icons/generation-dark.svg
      width: 44
      height: 44
    title: Edit and write
    details: One add to create sections and set options of any type; reals written as the shortest text that reads back exactly.
    link: /guide/writing
    linkText: Writing values
  - icon:
      light: /icons/introspection.svg
      dark: /icons/introspection-dark.svg
      width: 44
      height: 44
    title: Explore any file
    details: Sections by number or name, options by name, which section holds an option, positions, counts, loops, every pair at once.
    link: /guide/exploring
    linkText: Exploring a file
  - icon:
      light: /icons/semi.svg
      dark: /icons/semi-dark.svg
      width: 44
      height: 44
    title: Failures reported, never fatal
    details: An error or iostat on every call that can fail; a failed get leaves its value untouched, arrays are checked whole.
    link: /guide/errors
    linkText: Errors
  - icon:
      light: /icons/build.svg
      dark: /icons/build-dark.svg
      width: 44
      height: 44
    title: FoBiS, CMake or fpm
    details: Build it the way your project does; pure Fortran 2003+, tested with gfortran and nvfortran. GPL v3, or BSD and MIT for any use.
    link: /guide/installation
    linkText: Installation
---

<script setup>
import { VPTeamMembers } from 'vitepress/theme-without-fonts'

const authors = [
  {
    avatar: 'https://github.com/szaghi.png',
    name: 'Stefano Zaghi',
    title: 'Chief Yak Shaver & Serial Library Resurrector',
    desc: 'Wrote a parser for the one file format nobody thinks needs a parser, then gave it seven error codes for the ways it still goes wrong.',
    links: [{ icon: 'github', link: 'https://github.com/szaghi' }],
  },
]
</script>

## A tour

`ini`, a command line tool of about 50 lines built on FiNeR
([`docs/examples/src/tour.f90`](https://github.com/szaghi/FiNeR/blob/master/docs/examples/src/tour.f90)), lists the
sections of a file, reads a value, changes it and saves the file:

<div class="finer-casts">
  <img src="./examples/images/tour.svg" alt="An animated terminal session: ini lists the sections of case.ini, reads time.dt, sets it to 5e-5, reads it again, and reports an option that is missing">
</div>

## Quick start

::: code-group

```bash [FoBiS]
git clone https://github.com/szaghi/FiNeR && cd FiNeR
fobis fetch                                                # BeFoR64, FACE, PENF and StringiFor, into src/third_party
fobis build --mode finer-static-gnu                        # static/libfiner.a, its modules in static/mod
fobis build --mode tests-gnu && bash scripts/run_tests.sh  # the test programs, in exe/
```

```bash [installer]
# the latest release, into ~/.local; it asks for the build system (FoBiS, fpm or CMake) when you do not name one
curl -fsSL https://github.com/szaghi/FiNeR/releases/latest/download/install.sh | bash
```

```ini [fobos]
[dependencies]
deps_dir   = src/third_party
BeFoR64    = https://github.com/szaghi/BeFoR64 :: branch=master      # FiNeR's own dependencies:
FACE       = https://github.com/szaghi/FACE :: branch=master         # fobis fetch is not transitive
PENF       = https://github.com/szaghi/PENF :: branch=master
StringiFor = https://github.com/szaghi/StringiFor :: branch=master
FiNeR      = https://github.com/szaghi/FiNeR :: branch=master
```

```toml [fpm.toml]
# fpm fetches FiNeR's dependencies itself
[dependencies]
FiNeR = { git = "https://github.com/szaghi/FiNeR", branch = "master" }
```

:::

Load a file, then read typed values: the type of `val` picks the conversion (the tutorial's `heat` program, chapter 2).

<<< @/examples/snippets/heat_2-load.f90

<<< @/examples/snippets/heat_2-typed.f90

The [tutorial](/manual/) builds a complete program from here, chapter by chapter; the [cookbook](/manual/cookbook) has
a recipe for each everyday task; the [reference](/guide/features) says exactly what every method does; CMake, the
installer's options and the other compilers are in [Installation](/guide/installation).

## Gallery

What the tutorial's `heat` program prints, built with gfortran on the CPU: `scripts/gallery.sh` runs the examples
through `scripts/docs_examples.sh` and renders these windows from their outputs.

<div class="finer-gallery">

<figure>

[![The tutorial's heat program reads its case file: the title, the grid, the time step and its steps, a logical, the conductivity, a list of three probes](/gallery/reading.svg){.light-only}![The tutorial's heat program reads its case file: the title, the grid, the time step and its steps, a logical, the conductivity, a list of three probes](/gallery/reading-dark.svg){.dark-only}](/manual/tutorial/02-reading)

<figcaption>

**[Reading the case file](/manual/tutorial/02-reading)**: integers, reals, logicals, strings and lists, each from one
`get`.

</figcaption>
</figure>

<figure>

[![heat builds a results file from scratch with add: a summary, the probes as lists, a complex mode; it prints the file and saves it](/gallery/writing.svg){.light-only}![heat builds a results file from scratch with add: a summary, the probes as lists, a complex mode; it prints the file and saves it](/gallery/writing-dark.svg){.dark-only}](/manual/tutorial/06-writing)

<figcaption>

**[Writing from scratch](/manual/tutorial/06-writing)**: sections and options of any type with `add`, printed and saved.

</figcaption>
</figure>

<figure>

[![heat meets a missing file, a missing section, a value that is not an integer, an out-of-range value, an array too small: an error code each, the values kept](/gallery/errors.svg){.light-only}![heat meets a missing file, a missing section, a value that is not an integer, an out-of-range value, an array too small: an error code each, the values kept](/gallery/errors-dark.svg){.dark-only}](/manual/tutorial/08-robust)

<figcaption>

**[Robust input](/manual/tutorial/08-robust)**: every failure an error code or an I/O status, every value kept.

</figcaption>
</figure>

</div>

## Authors

<VPTeamMembers size="medium" :members="authors" />

Issues and pull requests are welcome: see [Contributing](/guide/contributing).

## License

FiNeR is available under your choice of license:

| License | SPDX | File |
|---|---|---|
| GNU General Public License v3 | `GPL-3.0-or-later` | [LICENSE.gpl3.md](https://github.com/szaghi/FiNeR/blob/master/LICENSE.gpl3.md) |
| BSD 2-Clause | `BSD-2-Clause` | [LICENSE.bsd-2.md](https://github.com/szaghi/FiNeR/blob/master/LICENSE.bsd-2.md) |
| BSD 3-Clause | `BSD-3-Clause` | [LICENSE.bsd-3.md](https://github.com/szaghi/FiNeR/blob/master/LICENSE.bsd-3.md) |
| MIT | `MIT` | [LICENSE.mit.md](https://github.com/szaghi/FiNeR/blob/master/LICENSE.mit.md) |

© [Stefano Zaghi](https://github.com/szaghi)
