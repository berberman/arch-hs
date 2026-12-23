# Changelog

`arch-hs` uses [PVP Versioning][1].
The changelog is available [on GitHub][2].

## Unreleased

- Remove the obsolete Hedgewars Haskell package mapping

- Recognize `ghcup` as a Haskell package

- Fetch the package name preset from GitHub Raw and fall back to the embedded preset when fetching or parsing fails

- Fix the ALPM-enabled build by isolating Template Haskell preset loading from runtime ALPM FFI dependencies

## 0.16.5

- Warn about language editions and extensions unsupported by the target GHC in `arch-hs-sync check --depcheck` and `arch-hs-plan`, including source pragmas in cached Git and Mercurial releases

- Use the same Cabal file for dependency checks and source paths when a repository contains multiple files for the same package and version

- Retry Git and Mercurial metadata that declares a newer `cabal-version` using the highest supported specification and warn about affected releases

- Block newly unmet dependency bounds in `arch-hs-plan` and `arch-hs-sync check --depcheck`, including upper bounds added or tightened by a Hackage revision

- Classify direct and reverse dependency failures by package pair across runtime, setup, build and test requirements in `arch-hs-sync`, `arch-hs-plan` and `arch-hs-rdepcheck`, while still reporting each failing range

- Check reverse dependencies separately for each target in sync, plan and rdepcheck. Count each distinct Cabal bound once, even when [extra] lists the dependency in multiple categories

- Compare coordinated upgrades against the installed Cabal requirements even when [extra] omits the dependency. Treat missing packages as unmet and keep unrelated failures when a version is unreadable

- Print `bumppkg <pkgbase> <newversion> 0` for each planned Arch package base before `dorebuild` in `arch-hs-plan`

## 0.16.4

- Recognize `oama` and `hedgewars` as Haskell packages and map `hedgewars` to `hedgewars-server`

- Report Git fallback repository names in sync checks instead of labeling every newer version as coming from Hackage

- Preserve build dependency provenance when runtime and test/build bounds initially match, preventing existing `MakeDepends` failures from blocking coordinated plans and sync checks

- Add a local `SRCDEST` fallback for Git and Mercurial repositories when a package or version is absent from Hackage. Use release tags as package versions, stripping an optional `v` prefix and `-release` suffix

- Map `elm-compiler` to the upstream `elm` package name and accept either exact name when discovering Git source directories

## 0.16.3

- Use Cabal metadata for the version in `[extra]` when `arch-hs` encounters a dependency whose latest Hackage release requires a newer Cabal parser

- Accept Arch package names alongside Hackage names in `arch-hs`, `arch-hs-plan`, `arch-hs-diff`, and `arch-hs-rdepcheck` targets and `--flag` assignments, using the existing name preset

- Add `arch-hs-plan --diff` to show `arch-hs-diff` reports for every package in the selected plan, including solver additions, using local revision 0 Cabal files and resolving new requirements against the whole planned update set and GHC toolchain

## 0.16.2

- Show `arch-hs-diff` metadata, dependency, and flag changes together in the existing report, with `-`/`+` markers and unchanged entries shown once, while retaining repository dependency checks

- Recognize `rts` and `system-cxx-std-lib` as part of GHC, and honor compiler `provides` metadata consistently in sync checks, Hackage distribution links, and ordinary update planning without excluding standalone versions of newer bundled libraries

- Resolve compiler-provided dependency versions in `arch-hs-plan`, `arch-hs-diff`, and sync dependency checks even when repository aliases are missing, using known GHC placeholder versions without bypassing version bounds

- Add `arch-hs-sync check --sort name|updated|pkgrel` and `--reverse`, using Arch build timestamps (newest first) or numeric package release numbers (lowest first)

- Preserve shell line continuations and spacing in generated PKGBUILDs by keeping Cabal license compatibility CPP outside the template module

- Combine planned update commit messages and `genrebuild -H` into a copyable `dorebuild 'rebuild with ...'` command

## 0.16.1

- Count existing direct dependency failures as `dep-old` warnings in `arch-hs-sync check --depcheck`, keeping only newly unmet dependencies blocking

- Speed up coordinated update solving in `arch-hs-plan --solve` with bounded constraint optimization, minimizing dependency blockers before release steps and pruning equivalent package choices and uncompetitive compiler alternatives

- Add `arch-hs-plan --debug` for solver progress and metadata diagnostics, and distinguish full-solution dependency conflicts from the selected partial plan's blockers

- Remove the obsolete `--ignore ghc-static` exclusion from generated GHC rebuild commands

- Automatically generate selective `uusi` commands for dependency bounds relaxed by Hackage revisions, retaining `--uusi` as a manual override

- Pass `MAKEFLAGS` to builds and show test details directly in generated PKGBUILDs

- Replace the `Cabal` dependency with `Cabal-syntax`, support its 3.16 license identifiers, and update dependency bounds and tested GHC versions to 9.6 through 9.12

- Fix Arch Linux CI by installing the planner's `yaml` dependency

## 0.16

- Add `arch-hs-plan` to check coordinated updates against dependencies and reverse dependencies, with optional search that automatically expands to blocking packages using the fewest incremental release steps

- Plan GHC toolchain updates using upstream bundled-library metadata without requiring a built Arch package, selecting the next stable release by default and rechecking repository packages with the proposed compiler

- Keep incremental `arch-hs-plan` updates when existing dependencies already exceed candidate upper bounds, reporting warnings instead of forcing later releases while retaining checks for new dependencies and newly unmet bounds

- Compare latest Cabal revisions with revision 0 in `arch-hs-plan`, showing only changed check outcomes while keeping planning decisions based on the latest revisions

- Print a combined commit message and a copyable `genrebuild -H` command using Arch package bases for planned updates, and hide unchanged bundled-library versions from GHC summaries

- Accept multiple targets with optional per-target versions in `arch-hs-rdepcheck`, checking their candidate metadata as one upgrade set, combining results by reverse dependency, and totaling failure counts

- Exclude GHC-provided tools such as `hsc2hs` from `arch-hs-sync check` by default, while retaining `--show-ghc-libs` to include them explicitly

- Add `elm-compiler` to the package name preset

## 0.15

- Handle unsupported Cabal formats in `arch-hs-sync` using Hackage index metadata for version checks and marking unparseable `--depcheck` candidates as unchecked

- Count newly unmet reverse dependency ranges as `rdep` and already unmet ranges as `rdep-old` in `arch-hs-sync check --depcheck` and `arch-hs-rdepcheck`

- Show existing reverse dependency failures as warnings and let `arch-hs-rdepcheck` exit successfully when no newly unmet ranges remain

- Compare the latest cabal revision with revision 0 in `arch-hs-rdepcheck`, showing differing ranges and results while keeping final totals and exit status based on the latest revision

- Improve colors and readability of reverse dependency checks and revision comparisons

## 0.14.1

- Keep `arch-hs-sync check --depcheck` suggestions on Hackage's non-deprecated preferred versions while still reading exact deprecated cabal files for current reverse dependency checks

- Treat `Cabal-syntax` as part of GHC libraries

## 0.14

- Teach `arch-hs-sync check` to report all newer non-deprecated Hackage versions

- Add `arch-hs-sync check --depcheck` and `--verbose` to show whether newer Hackage versions are currently upgradable and list blocking dependency and reverse dependency ranges

- Preserve Arch pkgrel in `arch-hs-sync check` output

- Show package licenses in `arch-hs-diff` output and handle unparseable [extra] versions without crashing

- Sort generated dependencies by mapped Arch package name

- Allow Diff 1.0 and add live extra database and CI test coverage

## 0.13

- Speed up the internal pacman database parser and restore the original explicit `--alpm` opt-in model for ALPM-enabled builds

- Make `arch-hs-diff` read revision 0 cabal files from the local Hackage index by default, with `--online` for Hackage downloads

- Include `--enable-debug-info` in generated PKGBUILD templates

- Update README documentation and remove the broken hackage-deps badge

## 0.12.3

- Teach `arch-hs-rdepcheck` to validate a candidate version against reverse dependency ranges

- Use the newest cached Hackage index when multiple mirrors are available

- Update supported GHC/Cabal dependency bounds

- Update name preset

## 0.12.2

- Fail `arch-hs-sync submit` when Hackage returns an unsuccessful upload status

- Allow algebraic-graphs 0.8

- Fix bounds for Diff

## 0.12.1

- Use license id from arch-web 0.3.2

- Allow Diff 0.5

- Add Cabal-syntax to NAME_PRESET.json

## 0.12.0.4

- Add gitit to name preset

- Update dependency versions

## 0.12.0.3

- Add hindent to name preset

## 0.12.0.2

- Add taffybar to name preset

## 0.12.0.1

- Add system-cxx-std-lib to ignoreList

## 0.12.0.0

- Update license mapping with new arch-web

- Don't skip the target if it's a missing dependency (#86)

- Use root domain for package URL submitted to Hackage

- Always generate check()

- Update dependency versions

- Update name preset

## 0.11.1.0

- Adapt to Arch Linux's git migration

## 0.11.0.0

- Add `arch-hs-rdepcheck`

- Support Cabal 3.6

- Fix datasubdir generation

- Update dependency versions

- Update name preset

## 0.10.2.0

- Don't treat special licenses as custom licenses

- Add `--datasubdir` to template

## 0.10.1.0

- Always generate `-f` or `-f-` for each flag in PKGBUILD

- Better prompt for missing packages

- Fix the bug that resolved targets were not filtered out correctly when processing sub-libraries

- Update name preset

## 0.10.0.0

- Add `arch-hs-sync list` to list Haskell packages in [community]

- Remove generating meta package

- Add `--install-deps` to call pacman to install all dependencies of a target

- Fix the list of packages to be packed is not consistent

- Add `--no-skip-missing` to consider abnormal dependencies in packaging

- Update dependency versions

- Update name preset

## 0.9.1.0

- Support Cabal 3.4

- Use the version of [`haskell-ghc`](https://archlinux.org/packages/community/x86_64/ghc/) to evaluate condition trees

- Fix the bug that sub-lib components appear wrongly in results

## 0.9.0.0

- Remove `arch-hs-submit` executable

- Add `arch-hs-sync` executable, which has two commands:

  - `arch-hs-sync submit` - the same as `arch-hs-submit` previously
  - `arch-hs-sync check` - check version inconsistencies between [community] and Hackage

- Improve CLI options:

  - values of `--skip` and `--flag` are no longer separated by comma
  - the options can be set many times, for example: `arch-hs -f packageA:flagA:true -f packageB:flagB:false`

- Update name preset

## 0.8.0.0

- Fix the bug that unable to run with dependency-free packages

- Do not generate PKGBUILDs for missing dependencies of the target

- Support resolving sub-libraries in `arch-hs-diff`

- Remove `falseList`, which `arch-hs-submit` no longer uses

## 0.7.1.0

- Bump ghc version to 8.10.4

- Fix some output formats

## 0.7.0.0

- Support dumping output of `arch-hs` to JSON

- Support resolving setup dependencies in `arch-hs-diff`

- Fix wrong concatenation direction of differentiating dependencies in `arch-hs-diff`

- Replace `req` with [`arch-web`](https://github.com/berberman/arch-web) and `http-client`

- Make `getLatestSHA256` become total function

## 0.6.2.0

- Use `Doc` to print prompt messages

- Fix wrong line feeds in `arch-hs-diff`

## 0.6.1.0

- Show dependens and makedepends in `arch-hs-diff` even if there is no difference between two target versions

- Bump ghc version to 8.10.3

- Fix an alignment error in `arch-hs-submit`

## 0.6.0.0

- Adopt [prettyprinter](https://hackage.haskell.org/package/prettyprinter)

- Support resolving `pkgconfigDepends` and `extraLibs` using pacman files db

- Support resolving custom-setup dependencies

- Add an option to force `arch-hs` to run even if the target is in [community]

- Adopt [Diff](https://hackage.haskell.org/package/Diff) in `arch-hs-diff` and `arch-hs-submit`

- Fix the bug that `ghc` is missing in depends

- Fix typo ([#35](https://github.com/berberman/arch-hs/pull/35))

- Update dependencies ([#34](https://github.com/berberman/arch-hs/pull/34))

## 0.5.0.0

- Add `TargetDisappearException` to complain if target is clearly not reachable

- Warn abnormal dependencies

- Clear trace file if is not empty

- Collect test dependencies recursively

- Drop meaningless `alpm_errno_t`

- Update name preset ([#30](https://github.com/berberman/arch-hs/pull/30) [#32](https://github.com/berberman/arch-hs/pull/32))

- Fix a typo ([#29](https://github.com/berberman/arch-hs/pull/29))

## 0.4.0.0

- [Alpm](https://www.archlinux.org/pacman/libalpm.3.html) support

- Fix sub-libraries handling ([#22](https://github.com/berberman/arch-hs/issues/22))

- Fix missing build tools ([#24](https://github.com/berberman/arch-hs/issues/24))

- Fix flag comparison in diff ([#25](https://github.com/berberman/arch-hs/issues/25))

- Fix pretty printing of flags

- Update name preset ([#26](https://github.com/berberman/arch-hs/pull/26))

## 0.3.0.0

- Update name preset

- Add check in submit

## 0.2.0.0

- More accurate naming conversion between hackage representation and archlinux representation, according to [NAME_PRESET.json](https://github.com/berberman/arch-hs/blob/master/data/NAME_PRESET.json)

- Clearer project structure

- More reasonable exceptions

- Provide versions of haskell packages in archlinux community

- Add `arch-hs-submit` executable

## 0.1.1.0

- Add uusi option

## 0.1.0.0

- Support sub-libraries ([#16](https://github.com/berberman/arch-hs/issues/16))

- Split `arch-hs-uusi` into [`uusi`](https://github.com/berberman/uusi)

- Better performance in dependency resolving

- Fix recommended package order

- Trace for dependency resolving

- More reasonable PKGBUILD template ([#17](https://github.com/berberman/arch-hs/issues/16) [#18](https://github.com/berberman/arch-hs/issues/16) [#19](https://github.com/berberman/arch-hs/issues/16) [#20](https://github.com/berberman/arch-hs/issues/16))

- Fix indentation of flags' pretty printing

## 0.0.0.0

- Initially created.

[1]: https://pvp.haskell.org
[2]: https://github.com/berberman/arch-hs/releases
