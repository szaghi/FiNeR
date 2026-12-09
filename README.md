<div align="center">

<picture>
  <source media="(prefers-color-scheme: dark)"  srcset="docs/public/logo-dark.svg">
  <source media="(prefers-color-scheme: light)" srcset="docs/public/logo.svg">
  <img src="docs/public/logo.svg" alt="FiNeR, the Kakko mark: a section bracket brushed in indigo" width="320">
</picture>

#### *Read, edit and write INI configuration files from modern Fortran, with typed values*

### **F**ortran **IN**I Pars**eR** and generator

> One type, `file_ini`, loads an INI file or string, reads its options as integers, reals, complex numbers, logicals
> or strings, scalars or lists, edits them and saves the result: pure Fortran 2003+, every failure reported.

[![Version](https://img.shields.io/github/v/release/szaghi/FiNeR?label=version)](https://github.com/szaghi/FiNeR/releases)
[![CI](https://github.com/szaghi/FiNeR/actions/workflows/ci.yml/badge.svg)](https://github.com/szaghi/FiNeR/actions/workflows/ci.yml)
[![Fortran](https://img.shields.io/badge/Fortran-modern-734f96?logo=fortran&logoColor=white)](https://fortran-lang.org/)
[![License: GPL v3](https://img.shields.io/badge/license-GPL%20v3-blue)](LICENSE.gpl3.md)
[![License: BSD-2](https://img.shields.io/badge/license-BSD--2--Clause-blue)](LICENSE.bsd-2.md)
[![License: BSD-3](https://img.shields.io/badge/license-BSD--3--Clause-blue)](LICENSE.bsd-3.md)
[![License: MIT](https://img.shields.io/badge/license-MIT-blue)](LICENSE.mit.md)

<div>
<table>
<tr>
<td><b>📂 Load files and strings</b><br><sub>Sections, the global section, three comment styles, inline comments, values on several lines, a custom separator, Windows line endings. <a href="https://szaghi.github.io/FiNeR/guide/syntax">The INI syntax</a></sub></td>
<td><b>🔤 Typed values</b><br><sub>One <code>get</code> for integers, reals (quad precision included), complex numbers, logicals and strings, scalars or lists, with defaults. <a href="https://szaghi.github.io/FiNeR/guide/reading">Reading values</a></sub></td>
</tr>
<tr>
<td><b>✏️ Edit and write</b><br><sub>One <code>add</code> to create sections and set options of any type; reals written as the shortest text that reads back exactly. <a href="https://szaghi.github.io/FiNeR/guide/writing">Writing values</a></sub></td>
<td><b>🔍 Explore any file</b><br><sub>Sections by number or name, options by name, which section holds an option, positions, counts, loops, every pair at once. <a href="https://szaghi.github.io/FiNeR/guide/exploring">Exploring a file</a></sub></td>
</tr>
<tr>
<td><b>🛡️ Failures reported, never fatal</b><br><sub>An <code>error</code> or <code>iostat</code> on every call that can fail; a failed <code>get</code> leaves its value untouched, arrays are checked whole. <a href="https://szaghi.github.io/FiNeR/guide/errors">Errors</a></sub></td>
<td><b>🧰 FoBiS, CMake or fpm</b><br><sub>Build it the way your project does; pure Fortran 2003+, tested with gfortran and nvfortran. GPL v3, or BSD and MIT for any use. <a href="https://szaghi.github.io/FiNeR/guide/installation">Installation</a></sub></td>
</tr>
</table>
</div>

<table>
<tr>
<td width="33%"><a href="https://szaghi.github.io/FiNeR/manual/tutorial/02-reading"><picture><source media="(prefers-color-scheme: dark)" srcset="docs/public/gallery/reading-dark.svg"><img src="docs/public/gallery/reading.svg" alt="The tutorial's heat program reads its case file: the title, the grid, the time step and its steps, a logical, the conductivity, a list of three probes"></picture></a><br><sub><b>Reading the case file</b>: integers, reals, logicals, strings and lists from one <code>get</code></sub></td>
<td width="33%"><a href="https://szaghi.github.io/FiNeR/manual/tutorial/06-writing"><picture><source media="(prefers-color-scheme: dark)" srcset="docs/public/gallery/writing-dark.svg"><img src="docs/public/gallery/writing.svg" alt="heat builds a results file from scratch with add: a summary, the probes as lists, a complex mode; it prints the file and saves it"></picture></a><br><sub><b>Writing from scratch</b>: sections and options of any type, printed and saved</sub></td>
<td width="33%"><a href="https://szaghi.github.io/FiNeR/manual/tutorial/08-robust"><picture><source media="(prefers-color-scheme: dark)" srcset="docs/public/gallery/errors-dark.svg"><img src="docs/public/gallery/errors.svg" alt="heat meets a missing file, a missing section, a value that is not an integer, an out-of-range value, an array too small: an error code each, the values kept"></picture></a><br><sub><b>Robust input</b>: every failure an error code, every value kept</sub></td>
</tr>
</table>

**[Full documentation](https://szaghi.github.io/FiNeR/)**: [start](https://szaghi.github.io/FiNeR/guide/) · [tutorial](https://szaghi.github.io/FiNeR/manual/) · [cookbook](https://szaghi.github.io/FiNeR/manual/cookbook) · [reference](https://szaghi.github.io/FiNeR/guide/features) · [API](https://szaghi.github.io/FiNeR/api/)

</div>

---

## Quick start

```bash
git clone https://github.com/szaghi/FiNeR && cd FiNeR
fobis fetch                                                # BeFoR64, FACE, PENF and StringiFor, into src/third_party
fobis build --mode finer-static-gnu                        # static/libfiner.a, its modules in static/mod
fobis build --mode tests-gnu && bash scripts/run_tests.sh  # the test programs, in exe/
```

or the latest release with the one-line installer, into `~/.local` (it asks for the build system, FoBiS, fpm or CMake,
when you do not name one; the [installation page](https://szaghi.github.io/FiNeR/guide/installation) has its options,
CMake and the other compilers):

```bash
curl -fsSL https://github.com/szaghi/FiNeR/releases/latest/download/install.sh | bash
```

as a FoBiS dependency, in the `fobos` of your project (then `fobis fetch && fobis build`):

```ini
[dependencies]
deps_dir   = src/third_party
BeFoR64    = https://github.com/szaghi/BeFoR64 :: branch=master      # FiNeR's own dependencies:
FACE       = https://github.com/szaghi/FACE :: branch=master         # fobis fetch is not transitive
PENF       = https://github.com/szaghi/PENF :: branch=master
StringiFor = https://github.com/szaghi/StringiFor :: branch=master
FiNeR      = https://github.com/szaghi/FiNeR :: branch=master
```

or as an fpm dependency, in your `fpm.toml` (fpm fetches FiNeR's dependencies itself):

```toml
[dependencies]
FiNeR = { git = "https://github.com/szaghi/FiNeR", branch = "master" }
```

Load a file, read typed values, change one and save it (the tutorial's `heat` program):

```fortran
use finer
use penf, only : I4P, R8P
type(file_ini)         :: case_file
integer(I4P)           :: cells, error, iostat
real(R8P)              :: dt, cfl
real(R8P), allocatable :: probes(:)

call case_file%load(filename='heat.ini', error=error)
call case_file%get(section_name='grid', option_name='cells', val=cells)   ! the type of val picks the conversion
call case_file%get(section_name='time', option_name='cfl', val=cfl, error=error, default=0.9_R8P)
allocate(probes(case_file%count_values(section_name='boundaries', option_name='probes')))
call case_file%get(section_name='boundaries', option_name='probes', val=probes)   ! a list
call case_file%add(section_name='time', option_name='dt', val=5.0e-5_R8P)          ! an option that exists: updated
call case_file%save(filename='restart.ini', iostat=iostat)
```

The [tutorial](https://szaghi.github.io/FiNeR/manual/) builds this program chapter by chapter, from a first file to
robust input; the [cookbook](https://szaghi.github.io/FiNeR/manual/cookbook) has a recipe for each everyday task; the
[reference](https://szaghi.github.io/FiNeR/guide/features) says exactly what every method does.

## Authors

**[Stefano Zaghi](https://github.com/szaghi)**
> *Chief Yak Shaver & Serial Library Resurrector* — wrote a parser for the one file format nobody thinks needs a parser, then gave it seven error codes for the ways it still goes wrong

## License

FiNeR is available under your choice of license:

| License | SPDX | File |
|---|---|---|
| GNU General Public License v3 | `GPL-3.0-or-later` | [LICENSE.gpl3.md](LICENSE.gpl3.md) |
| BSD 2-Clause | `BSD-2-Clause` | [LICENSE.bsd-2.md](LICENSE.bsd-2.md) |
| BSD 3-Clause | `BSD-3-Clause` | [LICENSE.bsd-3.md](LICENSE.bsd-3.md) |
| MIT | `MIT` | [LICENSE.mit.md](LICENSE.mit.md) |

© [Stefano Zaghi](https://github.com/szaghi)
