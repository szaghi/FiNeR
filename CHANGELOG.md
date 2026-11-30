# Changelog

All notable changes to this project are documented here.
Versions follow [Semantic Versioning](https://semver.org/).
Format follows [Keep a Changelog](https://keepachangelog.com/).

## [2.4.1] — 2026-11-30
### Documentation
- FiNeR depends on PENF, FACE, BeFoR64 and StringiFor


### Fixed
- **file_ini**: Mark_read moves the log's keys through a local pointer, for ifx up to 2026.1


## [2.4.0] — 2026-11-18
### Added
- **install**: The one-line installer

- **file_ini**: Unused_options lists the options never read through get


### Documentation
- Rewrite the documentation as tutorial, cookbook and reference


## [2.3.1] — 2026-11-10
### Changed
- **file_ini**: Drop the Ns counter, the sections array is the only count


### Documentation
- Adopt the Aizome identity, the Kakko section-bracket mark

- **claude**: Record the documentation identity and where its assets live

- **api**: Document the status returned by save and print


### Fixed
- **parse**: CRLF line endings, every CR dropped before the source is split into lines

- **add**: Find the section by its normalised name, padded names no longer drop options

- **io**: Save and print always define iostat and report the first failure

- **section**: Name() of a section without a name is an empty string

- **get**: Scan integers by hand, nvfortran no longer accepts 3.5 or overflows


## [2.3.0] — 2026-10-08
### Added
- **build**: Add fpm support


### Fixed
- **ci**: Run install smoke test from the release workflow


## [2.2.0] — 2026-10-02
### Changed
- **option**: Delegate real formatting to PENF compact str


## [2.1.0] — 2026-10-02
### Added
- **get**: Add get_string and default values for get

- **parser**: Keep options before the first section in a global section

- **option**: Support complex values in get, add and default


### Documentation
- **usage**: Document subsections as dotted section names


### Fixed
- **docs**: Untrack package-lock and pin esbuild for lock-free vite build

- **parser**: Report silent failures in parsing, get and add

- **install**: Document dependency fetch and run ctest from project root

- **option**: Report values that cannot be converted in get

- **build**: Exclude dependency docs and scripts from fobis builds

- **coverage**: Restrict coverage to src/lib

- **option**: Write reals as the shortest text that reads back exactly

- **parser**: Merge '[]' into the global section, drop '+' on integers

- **build**: Enable quad precision under cmake, repair makedoc rule

- **loop**: Keep loop state in the object, fix assignment, add tests ⚠ BREAKING CHANGE


## [2.0.10] — 2026-05-10
### Fixed
- **fobos**: Correct gcov-analyzer flag syntax in makecoverage-analysis rule

- **build**: Resolve parallel-build race with stringifor


### Security
- **scaffold**: Sync boilerplate from FoBiS 3.8.11


## [2.0.9] — 2026-03-02
### Fixed
- **install**: Skip fpm gracefully when fpm.toml is absent


## [2.0.8] — 2026-03-02
### Added
- **install**: Add fpm build support with fpm.toml guard


## [2.0.5] — 2026-02-19
### Documentation
- Add CLAUDE.md and update submodules

- Add VitePress site, rewrite README, and add release pipeline



