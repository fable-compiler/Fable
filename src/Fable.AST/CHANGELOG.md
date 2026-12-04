---
last_commit_released: 9170a73a6c7b1893e3c2415ab7d6b1e5f5c1fe8a
pre_release: beta
---

# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## 6.0.0-beta.1 - 2026-12-04

### 🏗️ Breaking changes

* *(all)* Support `AllowOverloadOnReturnType` overloads (#5403) ([45e35e18](https://github.com/fable-compiler/Fable/commit/45e35e18da6bcaed844a11f6e179c4e266379dcb))

### 🚀 Features

* *(all)* Update FCS to latest (F# 11, commit [66187a](https://github.com/ncave/fsharp/commits/66187a30e8bb81d571f0244d4bd64405182ca219/)) (#5350) ([f52e9291](https://github.com/fable-compiler/Fable/commit/f52e9291fd44818f6cc56638f3df3e31eea09147))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/c49d1ec5d1a491bfff65fe4bd6c71014cac9b321..9170a73a6c7b1893e3c2415ab7d6b1e5f5c1fe8a)</small></strong>

## 5.1.0 - 2026-09-08

### 🚀 Features

* Add Temporal dates and times (opt-in) (#4759) ([3e8f56f7](https://github.com/fable-compiler/Fable/commit/3e8f56f78345fbee8a4394c5452eb212264701f9))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/b471dc16fc3b5132af77b5974d1669c9b8220cca..c49d1ec5d1a491bfff65fe4bd6c71014cac9b321)</small></strong>

## 5.0.0 - 2026-04-21

* Stable release

## 5.0.0-rc.4 - 2026-04-07

### Added

* Add `Quote` to `Expr` (by @dbrattli)

## 5.0.0-rc.3 - 2026-03-20

### Added

* Add `IsInlineIfLambda` to `Fable.AST.Fable.Ident` (by @MangelMaxime)
* Revert typo in `Fable.AST.Fable.Type.Tuple` genericArgs (by @ncave)

## 5.0.0-rc.2 - 2026-03-10

### Added

* Add `GenericParamName` to `Witness` (by @MangelMaxime)

## 5.0.0-rc.1 - 2026-02-26

### Added

* [Beam] Add `Language.Beam` case and Erlang AST types (`Beam.AST.fs`) (by @dbrattli)

## 5.0.0-beta.3 - 2025-11-25

* [All] Fix #4221 Fable.Type union case arg names (by @ncave)

## 5.0.0-beta.2 - 2025-07-25

* [All] Support for Nullable Reference Types (by @ncave and @MangelMaxime)

## 5.0.0-beta.1 - 2025-02-16

### Added

* [All] Add support for module comments (by @ncave)

## 4.6.0 - 2025-01-28

* Stable release

## 4.6.0-beta.1 - 2025-01-28

### Fixed

* [All] Re-package with `--realsig+` to fix `Method not found: 'Boolean Fable.CompilerOptions.Equals` (by @nojaf)

## 4.5.0 - 2024-05-23

### Removed

* Remove `MemberRefInfo.Attributes` [GH-3817](https://github.com/fable-compiler/Fable/pull/3817) (by @DunetsNM)

### Added

* Add `MemberRefInfo.AttributeFullNames` [GH-3817](https://github.com/fable-compiler/Fable/pull/3817) (by @DunetsNM)

## 4.4.0 - 2024-02-13

### Changed

* Change `| TypeCast of expr: Expr * Type` to `| TypeCast of expr: Expr * typ: Type`

## 4.3.0 - 2023-09-29

### Added

* Add `Attributes` to `MemberRefInfo`

## 4.2.1 - 2022-10-31

* Get sources from PluginHelper

## 4.2.0 - 2022-09-09

* Add Entity.DeclaringEntity

## 4.1.0 - 2022-09-07

* Add IsInternal/IsPrivate to Entity and MemberFunctionOrValue

## 4.0.0 - 2022-09-01

* Stable AST for Fable 4

## 4.0.0-snake-island-alpha-001 - 2022-08-24

* Snake Island alpha release

## 3.1.1 - 2021-05-14

* Publish with icon and symbols @cartermp

## 3.1.0 - 2021-04-16

* Add GetOutputPath to PluginHelper

## 3.0.0 - 2020-12-04

* Official release

## 3.0.0-nagareyama-rc-001 - 2020-11-25

* Add `Expr.LetRec`
* Add `ScanForPluginsAttribute`
* Add `AST.Fable.File` argument to `MemberDeclarationPlugin.Transform`

## 3.0.0-nagareyama-beta-002 - 2020-10-27

* Add `MemberDecl.ExportDefault`

## 3.0.0-nagareyama-beta-001 - 2020-10-23

* Beta release
* Use string literals in ImportInfo

## 3.0.0-nagareyama-alpha-003 - 2020-10-22

* Add optional string tag to TypeCast
* Add methods from Compiler to PluginHelper
* Add CallMemberInfo to Call expr

## 3.0.0-nagareyama-alpha-002 - 2020-10-19

* Merge Member/Call plugins

## 3.0.0-nagareyama-alpha-001 - 2020-10-15

* First alpha release
