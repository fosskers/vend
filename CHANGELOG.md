# vend

## Unreleased

#### Added

- `vend get` now accepts a `--features` subflag which can accept any number of
  space-separated arguments. This list is then used to discriminate on
  `(:feature ...)` entries within a `.asd` file's `:depends-on` list. For
  example:

```
vend get --features ecl
```

Consider how this would affect the following dependency list:

```lisp
:depends-on (#:closer-mop
             #:flexi-streams
             (:feature (:not :ecl) #:float-features)
             #:trivial-gray-streams)
```

In this case, `:float-features` would not be fetched at all.

## 0.4.1 (2026-12-11)

#### Added

- `vend test` recognizes the [know][know] unit testing library.

[know]: https://github.com/fosskers/know

## 0.4.0 (2026-12-01)

#### Added

- Support for `NO_COLOR`. Set to `1`, `true`, or `yes` to disable all coloured output.
- Support for custom registry overrides. See the README.

#### Changed

- `vend get` can now also accept extra arguments to download specific packages
  you want generally available in your REPL, even if they aren't in your
  project's `.asd`.

## 0.3.3 (2026-04-25)

#### Added

- Access to `mgl-pax` subsystems.
- `cl-migratum` and its dependencies to the registry.

#### Fixed

- Accounted for repository migrations.

## 0.3.2 (2026-01-20)

#### Added

- More entries to the registry.

#### Changed

- `vend init` also generates a `.gitignore`.

#### Fixed

- An infinite recursion bug involving symlinks.

## 0.3.1 (2025-09-03)

#### Added

- Support for CMUCL.
- Many more entries to the registry.
- A tiny workaround for known packages that use `:package-inferred-system`.

## 0.3.0 (2025-08-04)

#### Added

- `vend eval` for running arbitrary Lisp from the command line with all your dependencies available.
- More entries to the registry.
- A `Makefile`.

#### Fixed

- When dependencies within `vendored/` were symlinked to another local folder,
  `vend graph` would occasionally count certain dependencies more than once.

## 0.2.1 (2025-05-31)

#### Fixed

- Support `mgl-pax`'s new system, `autoload`.

## 0.2.0 (2025-05-13)

#### Added

- `vend init` for creating minimal project skeletons.
- More entries to the registry.

## 0.1.5 (2025-02-08)

#### Added

- Support for [`clisp`][clisp].
- More entries to the registry.

#### Fixed

- `vend get`: support for truly local dependencies that aren't registered with `vend`.
- `vend test`: Under `parachute`, be more sensitive to the name of the specified
  testing `defpackage`.
- `vend test`: Only run a specified test package once, even if multiple parent
  systems refer to it.

[clisp]: https://gitlab.com/gnu-clisp/clisp

## 0.1.4 (2025-01-25)

#### Added

- New command: `vend test`. Supports:
  - `parachute`
  - `clunit2`
  - `fiveam`

#### Fixed

- Updated `transducers` dependency to fix a `.asd` detection edge case.

## 0.1.3 (2025-01-19)

#### Added

- New command: `vend search`.
- Support for Allegro (`alisp`).
- Numerous additions to the registry.

#### Fixed

- Restored support for `postmodern`.

## 0.1.2 (2025-01-17)

#### Added

- `vend check` also warns about dependencies that couldn't be fetched.
- Improved dependency scanning accuracy and performance.

## 0.1.1 (2025-01-15)

#### Added

- Dependency support for more large projects.

#### Fixed

- An odd additional message when dependency resolution fails.
- Ignore `.qlot/` if present.

## 0.1.0 (2025-01-13)

Initial release.
