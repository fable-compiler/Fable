---
last_commit_released: 531bf74b0ddea4fbdcf64627a7d66741d8839676
pre_release: beta
include:
  - ../fable-library-beam/
  - ../fable-library-dart/
  - ../fable-library-php/
  - ../fable-library-php/
  - ../fable-library-py/
  - ../fable-library-rust/
  - ../fable-library-ts/
  - ../Fable.Compiler/
  - ../Fable.Transforms/
  - ../Fable.AST/
  - ../../lib/
---

# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## 6.0.0-beta.5 - 2026-12-28

### 🏗️ Breaking changes

* *(js/ts)* Store union fields on the union object (#5505) ([6d29929a](https://github.com/fable-compiler/Fable/commit/6d29929aa44287c46082cf5e50f11ba1b21b376e))

### 🚀 Features

* *(all)* Support `Array.partitionWith` (#5485) ([2f4e0251](https://github.com/fable-compiler/Fable/commit/2f4e0251cb3d3898c54eec1a7170adb65bffc49b))
* *(all)* Support List.partitionWith (#5486) ([1eb3e51d](https://github.com/fable-compiler/Fable/commit/1eb3e51db27fcdbae11701e25c5734449e4b5306))
* *(all)* Support `Unchecked.withNull` (#5489) ([790f358d](https://github.com/fable-compiler/Fable/commit/790f358d180c18ff28da9aca8153c214185ad67d))
* *(all)* Support print and printn (#5490) ([0ab8abce](https://github.com/fable-compiler/Fable/commit/0ab8abce0214f616c7150bb0c4a7f4cf28cfa22b))
* *(all)* Support Set.partitionWith (#5496) ([974f59ee](https://github.com/fable-compiler/Fable/commit/974f59eea783fa33ce1b776828aa6bc72b95ceed))
* *(dart)* Add bigint and decimal support, enable ConvertTests  (#5473) ([79c1f226](https://github.com/fable-compiler/Fable/commit/79c1f226d4f61696a2a28e2dfaaabba5a5a8535a))

### 🐞 Bug Fixes

* *(all)* Keep `watch` running when a source file is locked (#5278) ([d81255cd](https://github.com/fable-compiler/Fable/commit/d81255cd490c75e7d35dd29f5c1534ae612dca17))
* *(all)* Do not lose project changes in watch mode (#5477) ([cade2800](https://github.com/fable-compiler/Fable/commit/cade28007324f1bf5e9a5c17eb3eb96ca890507e))
* *(all)* Apply `fable-disable` in `compileMultipleFilesToJavaScript` (#5481) ([8d728740](https://github.com/fable-compiler/Fable/commit/8d728740870d23d8365324bb07f3357cbd8352f5))
* *(all)* Call static abstract members through a type parameter (#5484) ([d261a5d2](https://github.com/fable-compiler/Fable/commit/d261a5d21d5dfb6121b7b495f58190606b03fc08))
* *(all)* Keep the order in `List.mapFoldBack` (#5492) ([8c4bc934](https://github.com/fable-compiler/Fable/commit/8c4bc934292dfb2efef472a2531b0b2f4b7177a6))
* *(all)* Evaluate partial application arguments in order (#5493) ([4e49d8e8](https://github.com/fable-compiler/Fable/commit/4e49d8e8df66710434696bc376fe1e978fac2d83))
* *(all)* Don't inline new mutable values into loops (#5500) ([b655655d](https://github.com/fable-compiler/Fable/commit/b655655d57c6d4756bbfca401e1dff5cd5cd1ebf))
* *(all)* Curry partial applications with the declared arity (#5516) ([66c8a54d](https://github.com/fable-compiler/Fable/commit/66c8a54d6e0827514615a5b50094ef9327301953))
* *(js/ts)* Call overrides of `Exception.Message` ([00893e63](https://github.com/fable-compiler/Fable/commit/00893e634933167f05901d8eec82aebbc365ecc9))
* *(js/ts)* Show an overridden `Message` in F# exception `ToString` ([13295873](https://github.com/fable-compiler/Fable/commit/132958734f27f48816d387a42a8981bc526bd92a))
* *(js/ts)* Let `Async.AwaitPromise` await any thenable (#5480) ([c54737a6](https://github.com/fable-compiler/Fable/commit/c54737a6ea8c91bf29d043f1a3241e6da40e4a7e))
* *(js/ts)* Leave static abstract members out of interfaces (#5483) ([a83b50db](https://github.com/fable-compiler/Fable/commit/a83b50dbb859f5c82f64063e807f1da2176040d4))
* *(js/ts)* Allow `String.Remove` to remove zero characters at the end (#5472) ([dc77637c](https://github.com/fable-compiler/Fable/commit/dc77637ce5e2210b48c282c996274a8940b8cbf9))
* *(js/ts)* Add missing `StringBuilder.Append` overloads (#5491) ([1f6c669c](https://github.com/fable-compiler/Fable/commit/1f6c669c9af522f9975be1ef3cad26890e2c0a20))
* *(js/ts)* Test seq cases of erased unions (#5495) ([fb9c173f](https://github.com/fable-compiler/Fable/commit/fb9c173f6bf60e7bf0fc9008d79ea1ef28abcfd3))
* *(js/ts)* Call ListCollector without extra arguments (#5497) ([fa1f0929](https://github.com/fable-compiler/Fable/commit/fa1f092939688922d834088cc8f56bf1163285f3))
* *(js/ts)* Keep the erased union type of union cases and `!^` (#5501) ([1af1e379](https://github.com/fable-compiler/Fable/commit/1af1e37939715c50458de794428d699c66516369))
* *(js/ts)* Improve Unicode category lookup (#5521) ([1a0a7595](https://github.com/fable-compiler/Fable/commit/1a0a75954416787bb931385b0a0df2c4b7edf9e0))
* *(js/ts)* Add missing Char methods and tests (#5522) ([531bf74b](https://github.com/fable-compiler/Fable/commit/531bf74b0ddea4fbdcf64627a7d66741d8839676))
* *(rust)* Import Choice when only its cases are used (#5482) ([a3a1db6a](https://github.com/fable-compiler/Fable/commit/a3a1db6ada1b777fe8f8d7271af1a98cc6ff1056))
* *(ts)* Type isArrayLike for erased union values (#5494) ([8c1b909e](https://github.com/fable-compiler/Fable/commit/8c1b909e1c49cb190e2deb9a614839923d401e1d))
* *(ts)* Type the arguments of `JS.spreadFunc` (#5498) ([3e651f6d](https://github.com/fable-compiler/Fable/commit/3e651f6daa462f56449ce9f6699e03427d280ec2))
* *(ts)* Type `jsOptions` objects with their interface (#5502) ([bdf18808](https://github.com/fable-compiler/Fable/commit/bdf18808eab662ceae71f087c80ff0d057f116aa))

### ⚡ Performance Improvements

* *(all)* Look up used names in the declaration scope first (#5488) ([5bd7c2f2](https://github.com/fable-compiler/Fable/commit/5bd7c2f22bc42ceaa1375c1a6438c77ee6b48906))
* *(js/ts)* Classify chars without the Unicode table (#5479) ([1f01f683](https://github.com/fable-compiler/Fable/commit/1f01f68301ba367d9bcbfb52064894e4f16f8d0b))
* *(js/ts)* Inline more array reads (#5478) ([35397cae](https://github.com/fable-compiler/Fable/commit/35397cae0bba9104c2539593f974f3df444940e6))
* *(js/ts)* Create list nodes with `new FSharpList` directly (#5506) ([3677f85f](https://github.com/fable-compiler/Fable/commit/3677f85f4700e28a189974447337273b472b334b))
* *(js/ts)* Keep one string in `StringBuilder` (#5508) ([0a755581](https://github.com/fable-compiler/Fable/commit/0a755581940f3a0fe2ebe9f14c1d12ce2ec65040))
* *(js/ts)* Read decimal and exponent strings in one pass in `Double.parse` (#5509) ([8c6144e9](https://github.com/fable-compiler/Fable/commit/8c6144e95bb7ca5e187e0aec1edd1c7566036224))
* *(js/ts)* Compile char conversions and comparisons to char codes (#5507) ([196e0348](https://github.com/fable-compiler/Fable/commit/196e03481f3f0762cf392826458b5005ec4a6e04))
* *(js/ts)* Read list fields directly in pattern matching (#5510) ([755509f0](https://github.com/fable-compiler/Fable/commit/755509f0b96a86e128416eeed46250dc1734bfb8))
* *(js/ts)* Convert F# lists with `List.toArray` where a seq is expected (#5511) ([ecdd0cbe](https://github.com/fable-compiler/Fable/commit/ecdd0cbe5b39d9cce4956177dfe094cf84afa6a7))
* *(js/ts)* Pass char codes to `Char.Is*` checks on indexed chars (#5512) ([575334fd](https://github.com/fable-compiler/Fable/commit/575334fdc5233a1b784aef22881fdcfbb1889927))
* *(js/ts)* Walk list nodes directly in List module functions (#5513) ([15cecce5](https://github.com/fable-compiler/Fable/commit/15cecce5fa024893f5e9213a88dbe92e00540eeb))
* *(js/ts)* Append `ListCollector` items as list nodes (#5514) ([3495697c](https://github.com/fable-compiler/Fable/commit/3495697cd31ca691ad5de15dfb03151ce0e3d57c))
* *(js/ts)* Faster `Map`, `Set`, `Dictionary` and `HashSet` (#5515) ([b2178261](https://github.com/fable-compiler/Fable/commit/b21782613a2fa353ec1fe155e08be2f8f8cd2615))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/a425ae7261f8f8f940065a57105fc8ff87cf7d7b..531bf74b0ddea4fbdcf64627a7d66741d8839676)</small></strong>

## 6.0.0-beta.4 - 2026-12-17

### 🏗️ Breaking changes

* *(js/ts)* Start fable-library 3 beta pre-releases (#5467) ([a425ae72](https://github.com/fable-compiler/Fable/commit/a425ae7261f8f8f940065a57105fc8ff87cf7d7b))

### 🐞 Bug Fixes

* Preserve insertion order in `List.insertManyAt` (#5456) ([f5a81f05](https://github.com/fable-compiler/Fable/commit/f5a81f059426f3cd79c600772b37f762a7475859))
* *(dart/beam)* Print float literals with an exponent correctly (#5452) ([41660692](https://github.com/fable-compiler/Fable/commit/416606926141e0c327fe630e7a6755bef8f2c293))
* *(js/ts)* Keep the last value of a duplicate key in `dict` (#5455) ([649e57b8](https://github.com/fable-compiler/Fable/commit/649e57b8a5d26c2bd31fdafece594ff70fc3e9c3))
* *(js/ts)* Read `"-0"` as zero in integer conversions ([91df3479](https://github.com/fable-compiler/Fable/commit/91df34797e175e35a70449a5baf0d669a0bbf7d1))
* *(js/ts/python)* Read and write `File` text like .NET (#5450) ([a4e996ea](https://github.com/fable-compiler/Fable/commit/a4e996eab56d9c93809745e7fedaab12fdf00332))
* *(python)* Use byte arrays in `File.ReadAllBytes` and `WriteAllBytes` (#5449) ([dc2cae87](https://github.com/fable-compiler/Fable/commit/dc2cae87de81c6d66cb5b4af2f4f7f76e0260ab9))
* *(python)* Name the `uint64` type `System.UInt64` (#5454) ([5dbf82eb](https://github.com/fable-compiler/Fable/commit/5dbf82eb286ef1210a1173a5b19b3839ca420a00))

### ⚡ Performance Improvements

* *(js/ts)* Generate equality members for records and unions (#5464) ([136f22d6](https://github.com/fable-compiler/Fable/commit/136f22d678989400a7a958bcf9070800aaabce8a))
* *(js/ts)* Add a fast path to parse plain decimal strings ([40135262](https://github.com/fable-compiler/Fable/commit/40135262b1d672aef3417aa76e8de5c35ecc0132))
* *(js/ts)* Skip `toStringOrEmpty` in `StringBuilder.Append(string)` (#5466) ([98939cc6](https://github.com/fable-compiler/Fable/commit/98939cc619b2f43110d7cdbcc5ead712fcb01b0c))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/0c9c4d4253d66dd8b78dce54e5b0ddf615d8f9eb..a425ae7261f8f8f940065a57105fc8ff87cf7d7b)</small></strong>

## 6.0.0-beta.3 - 2026-12-12

### 🐞 Bug Fixes

* *(beam)* Complete `Async` and `Task` APIs (#5435) ([968cccf1](https://github.com/fable-compiler/Fable/commit/968cccf1809ca249cc0c839f079a6d6c5dc43b17))
* *(python)* Support `OperationCanceledException` type tests and constructors (#5438) ([18fd1fb2](https://github.com/fable-compiler/Fable/commit/18fd1fb281f0d29e0f833cb45080f538f52ae8eb))
* *(rust)* Fix Printf.StringFormat (#5448) ([0c9c4d42](https://github.com/fable-compiler/Fable/commit/0c9c4d4253d66dd8b78dce54e5b0ddf615d8f9eb))

### ⚡ Performance Improvements

* *(js/ts)* Emit `int64` operations inline and skip wraps that cannot overflow (#5441) ([fcde19b9](https://github.com/fable-compiler/Fable/commit/fcde19b9d7f10a8b12a7795f441db29faa85b4e9))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/6c9f84159b4c3865779ca1ac34fdd3a61ab52707..0c9c4d4253d66dd8b78dce54e5b0ddf615d8f9eb)</small></strong>

## 6.0.0-beta.2 - 2026-12-09

### 🏗️ Breaking changes

* *(standalone)* Add the standard Fable defines (#5416) ([2482795b](https://github.com/fable-compiler/Fable/commit/2482795b2b524b9d7d2bbebb8e0f5869065dd83e))

### 🚀 Features

* *(all)* List the compiled packages in `precompiled_info.json` ([fd2d7f5c](https://github.com/fable-compiler/Fable/commit/fd2d7f5c722c569de6547069081430e8d409450a))
* *(all)* List the assembly references in `precompiled_info.json` (#5427) ([5578e4c0](https://github.com/fable-compiler/Fable/commit/5578e4c0eb9dc926ac415144985f4136bf9a6eca))
* *(js/ts/python)* Support Environment.ProcessorCount (#5365) ([c58e593b](https://github.com/fable-compiler/Fable/commit/c58e593b3c35dcc36f747253623c86d9b4000352))

### 🐞 Bug Fixes

* *(all)* Resolve inlined `LibraryImport` to the consumer fable-library (#5407) ([34d1b18b](https://github.com/fable-compiler/Fable/commit/34d1b18b86ba1428b7411255cb15fa4823d3a1df))
* *(all)* Give no `OutPath` to precompiled files with no output ([3f2b483c](https://github.com/fable-compiler/Fable/commit/3f2b483c78eb920d6800919e6de2890eb349460c))
* *(all)* Do not skip `precompile` when its artifacts are missing ([e2271a81](https://github.com/fable-compiler/Fable/commit/e2271a8166442862c8c461dffdb00a56d2adb301))
* *(all)* Do not forward `--pathmap:` to FCS in `fable precompile` ([e40c253a](https://github.com/fable-compiler/Fable/commit/e40c253a0a2f19bad5809bfd6f23ed60b1de1a00))
* *(all)* Store relative paths in `precompiled_info.json` ([8fe65c3f](https://github.com/fable-compiler/Fable/commit/8fe65c3f2424c8bf637dd9f8c6895cdff77c9674))
* *(all)* Give an error when a precompiled output file is missing ([e2e1ef89](https://github.com/fable-compiler/Fable/commit/e2e1ef893cb83b285704fa4c0bdb3d9131285b3f))
* *(all)* Reject a precompiled library of another language ([78835c74](https://github.com/fable-compiler/Fable/commit/78835c744721c097cbe01809fa635806f15196f8))
* *(all)* Keep the absolute import path to a file on another drive (#5431) ([2936cf82](https://github.com/fable-compiler/Fable/commit/2936cf824d52de1412ff6d8b96cdadfb061d5fdb))
* *(all)* Normalize the file of a warning range for `fable-disable` (#5432) ([5ac58d1b](https://github.com/fable-compiler/Fable/commit/5ac58d1b1106f5dbaa9225a8f0a07f8dc4f437b7))
* *(beam)* Make the `Async.StartChild` timeout a `TimeoutException` (#5429) ([6ed4aab2](https://github.com/fable-compiler/Fable/commit/6ed4aab253b570f7266b3c050e897d10198d3f03))
* *(beam)* Align Stopwatch ticks and complete API (#5105) ([821495f8](https://github.com/fable-compiler/Fable/commit/821495f81f5e0ae618329f0a897606f3c6af8a57))
* *(dart)* Fix printfn and ** operator (#5405) ([35345a73](https://github.com/fable-compiler/Fable/commit/35345a734d33ee1cb03c114a22e7b1ddb89ea51a))

### ⚡ Performance Improvements

* *(standalone)* Keep the decoded inline expressions of a library (#5428) ([9dd47317](https://github.com/fable-compiler/Fable/commit/9dd4731781f55c16243c7d2d4550e59a8b99cab6))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/9170a73a6c7b1893e3c2415ab7d6b1e5f5c1fe8a..6c9f84159b4c3865779ca1ac34fdd3a61ab52707)</small></strong>

## 6.0.0-beta.1 - 2026-12-04

### 🏗️ Breaking changes

* *(all)* Start Fable 6 beta pre-releases (#5401) ([8939e17d](https://github.com/fable-compiler/Fable/commit/8939e17d43c03e7ac3689290570b5b0d8de22b63))
* *(all)* Support `AllowOverloadOnReturnType` overloads (#5403) ([45e35e18](https://github.com/fable-compiler/Fable/commit/45e35e18da6bcaed844a11f6e179c4e266379dcb))

### 🚀 Features

* *(all)* Update FCS to latest (F# 11, commit [66187a](https://github.com/ncave/fsharp/commits/66187a30e8bb81d571f0244d4bd64405182ca219/)) (#5350) ([f52e9291](https://github.com/fable-compiler/Fable/commit/f52e9291fd44818f6cc56638f3df3e31eea09147))
* *(js/ts)* Warn when a date/time API drops sub-millisecond precision (#5339) ([8c1dcb33](https://github.com/fable-compiler/Fable/commit/8c1dcb33b9ec1136e331fe13d2b405c6a2e00a13))
* *(js/ts/python)* Support MailboxProcessor.TryReceive and Receive timeouts (#5360) ([dd4af742](https://github.com/fable-compiler/Fable/commit/dd4af742868b1ee1513f32a717ea47f102ea907b))

### 🐞 Bug Fixes

* Keep the output of a project's ancestor directories inside outDir (#5366) ([d89368b4](https://github.com/fable-compiler/Fable/commit/d89368b48e66adfb6a8b02145205aaed20f455cb))
* Compile struct tuple patterns inside array patterns (#5363) ([87155479](https://github.com/fable-compiler/Fable/commit/871554798fb9aa0a30ef9c07eb209a6bd79a4a9f))
* *(all)* Return the property members of an entity in a stable order (#5331) ([6055a941](https://github.com/fable-compiler/Fable/commit/6055a9417c620906a87b21cd67b54a06de25f5b9))
* *(all)* Rebuild string templates from F# 11 interpolation (#5353) ([fc54353a](https://github.com/fable-compiler/Fable/commit/fc54353af0bd2906ea88f1b00ca7d8eda65bcce8))
* *(all)* Rename repeated `InlineIfLambda` lambda copies (#5370) ([ab97efde](https://github.com/fable-compiler/Fable/commit/ab97efde179a5a7bd9a0ff6b8a23670b33785d54))
* *(all)* Update FCS-Fable to latest (#5390) ([1fa014d0](https://github.com/fable-compiler/Fable/commit/1fa014d0c3cb976480bf5e85d9b8507842ee3a51))
* *(all)* Use FCS built with --realsig- (#5391) ([88de25e0](https://github.com/fable-compiler/Fable/commit/88de25e05dddfff5a556ae7bf30a043e2a60ed9c))
* *(all)* Support struct record sources in spreads (#5355) ([b24fdd43](https://github.com/fable-compiler/Fable/commit/b24fdd431e1e208151131a746b432494e22d658b))
* *(js/ts)* Add `TimeSpan.MaxValue`, `UnixEpoch` and `TimeSpan.Equals` (#5333) ([c5e11cf5](https://github.com/fable-compiler/Fable/commit/c5e11cf5c659eec871bbd6906726b37c43c2ea0b))
* *(js/ts)* Validate `Regex` `count`, `startat` and timeout arguments (#5337) ([6aebb8f8](https://github.com/fable-compiler/Fable/commit/6aebb8f8b1bbe80ffd238db0d058fc6efe63dcca))
* *(js/ts)* Support `DateTime`/`DateTimeOffset` microsecond constructors (#5338) ([a8f8a711](https://github.com/fable-compiler/Fable/commit/a8f8a711490e21fa93773687b5c15ba2eade3867))
* *(js/ts)* Throw .NET exception types in `Dictionary`, add `TryAdd` (#5334) ([045539ad](https://github.com/fable-compiler/Fable/commit/045539ad25c414e697318ce7b6a2203e504ee836))
* *(js/ts)* Apply `reduceBack` from the last element (#5341) ([d6294872](https://github.com/fable-compiler/Fable/commit/d62948728a2ccd458237330545d491867ccc4250))
* *(js/ts)* Align tasks and cancellation with .NET (#5199) ([4c9a619d](https://github.com/fable-compiler/Fable/commit/4c9a619d3019e92cf6cddf14fd937737d7acdad2))
* *(js/ts)* Unwrap generic `Some null` and inline `.Value` (#5342) ([b7120c33](https://github.com/fable-compiler/Fable/commit/b7120c33357822df607fa9c22c3cf2a2b6dd70f9))
* *(js/ts)* Match .NET for `sprintf` float formats (#5400) ([4a2cc0fd](https://github.com/fable-compiler/Fable/commit/4a2cc0fdfc07d40b4b1d373a1c100442ab91c778))
* *(js/ts)* Match .NET for array errors and edge cases (#5404) ([9170a73a](https://github.com/fable-compiler/Fable/commit/9170a73a6c7b1893e3c2415ab7d6b1e5f5c1fe8a))
* *(js/ts/python)* Make MailboxProcessor disposable (#5364) ([306438b8](https://github.com/fable-compiler/Fable/commit/306438b87216259390b6e58515cd7a732733e1d4))
* *(js/ts/python)* Project each element once in sortBy (#5367) ([82f39c02](https://github.com/fable-compiler/Fable/commit/82f39c02ecdd5cdaa2f2755c17ea934dadb1e855))
* *(js/ts/python)* Support `[<ParamArray>]` in constructors (#5397) ([f4e74d22](https://github.com/fable-compiler/Fable/commit/f4e74d2242aa4eb9c4e65623d5856f986b872c89))
* *(js/ts/python/dart)* Keep the sign of `Set` hash (#5398) ([d24c70ba](https://github.com/fable-compiler/Fable/commit/d24c70baa2ebb46d0afb6ef5d6414f5bd607268e))
* *(js/ts/python/dart/beam)* Match only `System.Exception` in `Failure` (#5396) ([f3428a3a](https://github.com/fable-compiler/Fable/commit/f3428a3a1cabb75dfc53d52470b76e954c521c07))
* *(js/ts/python/dart/rust/beam)* Break min and max ties like FSharp.Core (#5198) ([bbba1dd1](https://github.com/fable-compiler/Fable/commit/bbba1dd11a6b51f9eec4c330795a22c097f2193a))
* *(python)* Match .NET in `Regex.Matches`, `Regex.Replace` and `Regex.Split` ([135b7343](https://github.com/fable-compiler/Fable/commit/135b7343616c5eea4f2861a24dce12032d16755e))
* *(python)* Make `_exprN`, `_arrowN`, `ObjectExprN` names deterministic (#5332) ([f0852781](https://github.com/fable-compiler/Fable/commit/f08527819cccf6b247fbdaa8765944a4b32a201e))
* *(python)* Draw what .NET draws from a seeded System.Random (#5357) ([7bccf4ee](https://github.com/fable-compiler/Fable/commit/7bccf4eed25875dae8b35e6a40fe37e2b6aec517))
* *(python)* Complete Stopwatch semantics and API (#5104) ([7442d683](https://github.com/fable-compiler/Fable/commit/7442d683f808411055c74e28caf0aee4bd2a2ae1))
* *(python)* Mix typed and generic arrays in `Array.append` and `concat` (#5393) ([82a46247](https://github.com/fable-compiler/Fable/commit/82a462478f6fc2507e1715a2edfda64826d97bfe))
* *(python)* Support Array.replicate (#5358) ([a7a05b90](https://github.com/fable-compiler/Fable/commit/a7a05b90da86702d91e90342d3d8a4de3ee7eb41))
* *(rust)* Support Console.Error.WriteLine (#5117) ([d7c27a6e](https://github.com/fable-compiler/Fable/commit/d7c27a6ed4cae43aebd4bb774a64bc04cc8cca48))
* *(rust)* Support more `TextWriter` members (#5387) ([87c71c7b](https://github.com/fable-compiler/Fable/commit/87c71c7bad93faa9552066057c0979662bc3b929))
* *(rust)* More Array tests (#5402) ([4bdc2558](https://github.com/fable-compiler/Fable/commit/4bdc25586e58cc5c4d8621364cc767761597f90a))
* *(ts)* Enable `isolatedModules`, `noPropertyAccessFromIndexSignature` and `noUncheckedSideEffectImports` ([ee8bf736](https://github.com/fable-compiler/Fable/commit/ee8bf7360be86fcb43727f13d7f914773a20bd6a))
* *(ts)* Enable `exactOptionalPropertyTypes` ([85127aff](https://github.com/fable-compiler/Fable/commit/85127aff55e57813ee4ec3b39bf1ea1cfb32174d))

### ⚡ Performance Improvements

* *(js/ts)* Emit `new Array(n).fill(x)` for `Array.zeroCreate` (#5335) ([53f56a39](https://github.com/fable-compiler/Fable/commit/53f56a397e51ad8afa9384e2cb75a820e5962c0a))
* *(js/ts)* Skip `setItem` bounds check in `Array` library loops (#5336) ([1cb28f76](https://github.com/fable-compiler/Fable/commit/1cb28f7650eee5c1afec0fe1e113e15157b0d28e))
* *(js/ts)* Use loops for `Array` functions on typed arrays (#5340) ([e62ba45f](https://github.com/fable-compiler/Fable/commit/e62ba45ff434936bed537dc3fadec9df4bf38153))
* *(js/ts)* Make `float` and `float32` to string faster (#5380) ([5b557dbf](https://github.com/fable-compiler/Fable/commit/5b557dbf914a987336d5dd53a48f0aa853d99c6d))
* *(js/ts)* Speed up structural `equals` and `compare` (#5381) ([8bbcf86b](https://github.com/fable-compiler/Fable/commit/8bbcf86b9dbae02684f26100fbc014cdc3c6297b))
* *(js/ts)* Keep the date format parser out of `sprintf` bundles (#5382) ([f2c34c18](https://github.com/fable-compiler/Fable/commit/f2c34c1846af3c14fc74084617802ebbe101ac1f))
* *(js/ts/python)* Parse the XML doc summary without a `Regex` (#5379) ([144c4ba7](https://github.com/fable-compiler/Fable/commit/144c4ba7308f4d514e0bf394d4a2f34438fcf72e))
* *(python)* Project keys once in `Array.sortBy`/`sortInPlaceBy` (#5395) ([573b4563](https://github.com/fable-compiler/Fable/commit/573b45631308cff8553a0a575d06ea8c1dad6305))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/1b98e05f7319e14827edfa6a1c27db52e99ac766..9170a73a6c7b1893e3c2415ab7d6b1e5f5c1fe8a)</small></strong>

## 5.27.0 - 2026-11-20

### 🐞 Bug Fixes

* *(all)* Pass defaults for DefaultValue fields to ctors (#5267) ([cc94c9cc](https://github.com/fable-compiler/Fable/commit/cc94c9ccba1100c39f9764e8511040bbb34be249))
* *(all)* Copy mutable struct records by value (#5270) ([f9657ad3](https://github.com/fable-compiler/Fable/commit/f9657ad304803ff00c9a2ada398b5f586ad74e53))
* *(all)* `groupBy` and `countBy` with NaN keys (#5307) ([d422d3d2](https://github.com/fable-compiler/Fable/commit/d422d3d2bca6279b0fe34aa7adcceb58124a3de0))
* *(all)* Match .NET for float ranges with a step (#5310) ([2b5aa6e3](https://github.com/fable-compiler/Fable/commit/2b5aa6e31781f75689d368020fe3e2b161572c1c))
* *(all)* Distinguish delegates in overload suffixes (#5274) ([40bd93ca](https://github.com/fable-compiler/Fable/commit/40bd93ca169488aeebcaf3d75e16d70261ceea51))
* *(all)* Read more `for` loop bounds once like .NET (#5287) ([1d9fe050](https://github.com/fable-compiler/Fable/commit/1d9fe050fb8f0a08c9b791f902d4035ddcb11c92))
* *(all)* Name anonymous record types in reflection (#5322) ([bb8f745e](https://github.com/fable-compiler/Fable/commit/bb8f745eb94c32296adcb8fc86431d7ccd9be830))
* *(all)* Stop integer ranges at the bounds of their type (#5324) ([e9c68b6b](https://github.com/fable-compiler/Fable/commit/e9c68b6bebe59019b54a3355ebd45cebc8c60807))
* *(dart)* Compile `nan` and `infinity` to Dart constants (#5325) ([93e0ce70](https://github.com/fable-compiler/Fable/commit/93e0ce703cafdd4bb54f409a954693c3afa616e6))
* *(js/ts)* Keep TimeSpan.Ticks exact for big values (#5250) ([3c1cea99](https://github.com/fable-compiler/Fable/commit/3c1cea99d30edc2cf3fa5dbeb3a3e6a00e97235a))
* *(js/ts)* Evaluate the Array.create count once ([66ace468](https://github.com/fable-compiler/Fable/commit/66ace46864b628dd4a5b8b71f121c282892f2e0e))
* *(js/ts)* Evaluate for loop bound once (#5282) ([62378c8b](https://github.com/fable-compiler/Fable/commit/62378c8bd5bfdaed907df11619a3362b86dd522b))
* *(js/ts)* Truncate 8/16-bit bitwise results and mask shift counts (#5302) ([eea3ef98](https://github.com/fable-compiler/Fable/commit/eea3ef980b3223dfacb8ca4a3549ecb622a26c8c))
* *(js/ts)* `IReadOnlyList` indexer and failed `Regex` match members (#5301) ([0adb969d](https://github.com/fable-compiler/Fable/commit/0adb969d86f610b3557346ab4745cd461c066414))
* *(js/ts)* Wrap integer arithmetic like .NET (#5304) ([e453d983](https://github.com/fable-compiler/Fable/commit/e453d983cd2c695de572eb547705397459e64a04))
* *(js/ts)* Print valid regex literal for `Regex("")` (#5306) ([a0b15375](https://github.com/fable-compiler/Fable/commit/a0b15375e23d1354ee2443f7e8e727bc330be3ee))
* *(js/ts)* `string` and `ToString()` on `DateTimeOffset` like .NET (#5308) ([4f1c7016](https://github.com/fable-compiler/Fable/commit/4f1c7016834531d0de0b81322180dc72e6fe36d1))
* *(js/ts)* Throw `OverflowException` in `abs` and `pown` (#5309) ([e7333e81](https://github.com/fable-compiler/Fable/commit/e7333e8194d1ec5c0da14dce43ec32e9cd0f9904))
* *(js/ts)* Make `String.Replace` and ignore-case comparisons match .NET (#5283) ([a29dbb69](https://github.com/fable-compiler/Fable/commit/a29dbb69bdd9db3418c9386a42a21d0d4fb26d5c))
* *(js/ts)* Reject integer formats .NET rejects (#5273) ([f6144e89](https://github.com/fable-compiler/Fable/commit/f6144e89f8004935f083eb58f2c3fabcb4910a52))
* *(js/ts)* Support NumberStyles in BigInteger parsing (#5276) ([e3a5cc50](https://github.com/fable-compiler/Fable/commit/e3a5cc50adff708ee17052628b5d6e684e040295))
* *(js/ts)* Follow `NumberStyles` in integer `Parse` and `Convert` (#5313) ([0506b4b5](https://github.com/fable-compiler/Fable/commit/0506b4b5dbff4acc609dea9b552039941a9ae015))
* *(js/ts)* Ignore `matchTimeout` in static `Regex` calls ([9dbc68bb](https://github.com/fable-compiler/Fable/commit/9dbc68bbc68c5da36d5b2bddb685acb3fad94d37))
* *(js/ts)* Wrap -0.0 in parens when negated (#5296) ([13f1f621](https://github.com/fable-compiler/Fable/commit/13f1f621d1870deff925fc71fbec29e8e0525021))
* *(js/ts)* Add `Regex` group members, .NET group order (#5314) ([103875f6](https://github.com/fable-compiler/Fable/commit/103875f6f91ed13a590590a86fde7ee88f684284))
* *(js/ts)* `Regex.Matches`/`Split` hang and `startat` like .NET (#5320) ([a62efd32](https://github.com/fable-compiler/Fable/commit/a62efd32e11cec2659dfffc621242a02ffa19d2f))
* *(js/ts)* Keep Char.ToUpper/ToLower to one char like .NET (#5319) ([235bb0ff](https://github.com/fable-compiler/Fable/commit/235bb0ffcfc580873aecb28eb19c192f430ee5fc))
* *(js/ts/python)* Support explicit constructors with as and then (#5235) ([f8bfce33](https://github.com/fable-compiler/Fable/commit/f8bfce3393da131243c3e3daebad015ec18cf42f))
* *(js/ts/python)* Handle cyclic records in formatting (#5298) ([78a006a5](https://github.com/fable-compiler/Fable/commit/78a006a58ed4f3032e9fa8923e0d31676af88f6a))
* *(js/ts/python)* Support `Option.count` and `Match.NextMatch` (#5300) ([22a8ee46](https://github.com/fable-compiler/Fable/commit/22a8ee4628db78b0afed5a270e0f39f34d94029b))
* *(js/ts/python/beam)* Make a failed `Regex.Match` behave like `Match.Empty` (#5321) ([1644eeb7](https://github.com/fable-compiler/Fable/commit/1644eeb717295a905b4d8cdb3fcf4e3bd25e134f))
* *(python)* Handle `MinValue / -1` on sized integers (#5312) ([2110d797](https://github.com/fable-compiler/Fable/commit/2110d7974f30e958c6162100028a963b7d790de7))
* *(python)* Respect maxDegreeOfParallelism and cancel on failure in Async.Parallel (#5316) ([d512a7c2](https://github.com/fable-compiler/Fable/commit/d512a7c245da583a1413651dd8c4c53e185a33b9))
* *(python)* Compile `ContainsKey` to `in` in any position (#5326) ([1b98e05f](https://github.com/fable-compiler/Fable/commit/1b98e05f7319e14827edfa6a1c27db52e99ac766))
* *(rust)* Wrap async test bodies with runSynchronously (#5289) ([f51333f4](https://github.com/fable-compiler/Fable/commit/f51333f48b8f7d05b15b9b50fd58fb9283cc04a7))
* *(rust)* Mask shift counts like .NET (#5303) ([c353f703](https://github.com/fable-compiler/Fable/commit/c353f703decdaf656b1bdabc4563fedf8a1523c4))
* *(rust)* Return empty group for out of range `Groups` index (#5305) ([a15ceb17](https://github.com/fable-compiler/Fable/commit/a15ceb17b2474e9c46b2e26876b1eb541553745a))

### ⚡ Performance Improvements

* *(js/ts)* Read arrays at the call site (#5264) ([dd668b28](https://github.com/fable-compiler/Fable/commit/dd668b28234708ef2bc04b9056d1548f92552dcb))
* *(js/ts)* Read string chars at the call site ([07a38e76](https://github.com/fable-compiler/Fable/commit/07a38e764b1dd8fb79b4374df2aa22c18e0b7fce))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/7d46c71405542c6d6e4a0204251f4b704efac847..1b98e05f7319e14827edfa6a1c27db52e99ac766)</small></strong>

## 5.26.0 - 2026-11-03

### 🚀 Features

* *(js/ts/python/dart/rust/beam)* Support Convert.ToHexString, ToHexStringLower and FromHexString (#5204) ([3a3acf4e](https://github.com/fable-compiler/Fable/commit/3a3acf4ee213abb07fc4f7b98af69a6f8e68b571))

### 🐞 Bug Fixes

* *(all)* Recompile when a source file is added or its output is missing (#4870) ([a782afce](https://github.com/fable-compiler/Fable/commit/a782afcea79f91bc5649e7db5eea57f9d11a1529))
* *(all)* Keep reads of imported mutable values in place (#5242) ([1190dfa5](https://github.com/fable-compiler/Fable/commit/1190dfa5e5f12793fc2b3b2d15a24afb8253bce3))
* *(all)* Give imported .fsx files their output extension (#5241) ([60771e07](https://github.com/fable-compiler/Fable/commit/60771e077577fdcdf5e40e82630cf88e8cfad560))
* *(all)* Rename idents of a witness inlined twice (#5249) ([1e41dcc5](https://github.com/fable-compiler/Fable/commit/1e41dcc5ac5a990a81aa15d43921d824b5466740))
* *(js/ts)* Round float32 results like .NET (#5222) ([7b176e7e](https://github.com/fable-compiler/Fable/commit/7b176e7e13bee118a21b8358e6eed65c19ac9549))
* *(js/ts)* Unescape doubled braces in String.Format (#5231) ([24e01fd3](https://github.com/fable-compiler/Fable/commit/24e01fd30e3eec7571816b4d6cc9f6281cce0de4))
* *(js/ts)* Treat null as empty in String.Join and Concat (#5230) ([a7dcab8d](https://github.com/fable-compiler/Fable/commit/a7dcab8d770ac56f825e15361df7b2e05f618e5e))
* *(js/ts)* Support MidpointRounding in Math.Round (#5233) ([5a7ea990](https://github.com/fable-compiler/Fable/commit/5a7ea990b76c928564364f4844fc9a3666b612fc))
* *(js/ts)* Print null strings as empty ([6c22c162](https://github.com/fable-compiler/Fable/commit/6c22c162674a167e43e49ad0698f426123bc35f4))
* *(js/ts)* Match Dictionary/HashSet array keys by reference (#5239) ([1d77d628](https://github.com/fable-compiler/Fable/commit/1d77d6282b8dea284bca3cff9a6455e561575e3a))
* *(js/ts)* Round exact midpoints to even in numeric formats (#5245) ([350a3900](https://github.com/fable-compiler/Fable/commit/350a390071473bb4e93fb055a3876d7b3215ada1))
* *(js/ts)* Round Math.Round ties on the exact value (#5254) ([8014fb20](https://github.com/fable-compiler/Fable/commit/8014fb20fed77653aa8f119cfb080d86b59ae408))
* *(js/ts)* Escape */ in JSDoc comments (#5255) ([1072231c](https://github.com/fable-compiler/Fable/commit/1072231c4c64467547d7f69ab741824f2e1a522c))
* *(js/ts)* Write floats like .NET's ToString (#5246) ([c958156c](https://github.com/fable-compiler/Fable/commit/c958156c9f5eb631d78ac331e93c4cfa85e0962a))
* *(js/ts)* Keep format of interpolated StringFormat (#5248) ([03712db9](https://github.com/fable-compiler/Fable/commit/03712db9d22e3aa685ec9181aea3ee5c90bb7303))
* *(js/ts)* Write negated integer zero without a sign (#5256) ([ce7fc717](https://github.com/fable-compiler/Fable/commit/ce7fc717c7597b133dc6f999f88a15b2fb636d65))
* *(js/ts)* Evaluate reflection parents lazily (#5243) ([7d46c714](https://github.com/fable-compiler/Fable/commit/7d46c71405542c6d6e4a0204251f4b704efac847))
* *(js/ts/python)* Call base ctor from explicit constructors (#5226) ([508026e7](https://github.com/fable-compiler/Fable/commit/508026e73511f2636245515b8ec9476176e34b5c))
* *(js/ts/python)* Clamp negative slice bounds like .NET (#5232) ([7319a994](https://github.com/fable-compiler/Fable/commit/7319a994a9c3be7d31348d29d2c464482b5f21f9))
* *(js/ts/python/dart/rust/beam)* Use FSharp.Core's algorithms for random collection functions (#5197) ([dd860cc1](https://github.com/fable-compiler/Fable/commit/dd860cc179e0802d46eebb4110580e1edbf64cb8))
* *(rust)* Inline hashing, more Decimal tests (#5236) ([705b6b70](https://github.com/fable-compiler/Fable/commit/705b6b70bf0b732811bd6e69cfc8fc0614b831c7))
* *(ts)* Declare Mangle(false) interface members unmangled (#5234) ([86c00004](https://github.com/fable-compiler/Fable/commit/86c000041f286668353615003692b07e9082ff01))
* *(ts)* Extend library classes for BCL collection bases (#5240) ([d82ef893](https://github.com/fable-compiler/Fable/commit/d82ef8932c58ddc73ff5aa6ca669be86aedbe9db))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/cac5ddd9a99205e0bb5272f1ffd8f0cca937824c..7d46c71405542c6d6e4a0204251f4b704efac847)</small></strong>

## 5.25.0 - 2026-10-29

### 🚀 Features

* *(js/ts)* Support the "R" numeric format and choose "G" notation like .NET (#5212) ([24d9c41a](https://github.com/fable-compiler/Fable/commit/24d9c41ad69993f0c4e843558133bcd787a960d4))
* *(js/ts/python/dart/beam)* Support ArgumentException.ParamName (#5203) ([8ed77788](https://github.com/fable-compiler/Fable/commit/8ed7778893bab48c7dd41d7322d26d2bcaba6d99))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/ce886964cb4521dc4c01c8da089b97c9d9742814..cac5ddd9a99205e0bb5272f1ffd8f0cca937824c)</small></strong>

## 5.24.0 - 2026-10-29

### 🚀 Features

* *(all)* Error on unsupported RegexOptions at compile time (#5180) ([a8cbc5dc](https://github.com/fable-compiler/Fable/commit/a8cbc5dc0c3a96639028057e132b39e559f40ced))
* *(js/ts/python/dart)* Support Nullable conversions (#5183) ([6efa86d3](https://github.com/fable-compiler/Fable/commit/6efa86d35c5943dc8bbb6da0f27cc37095276064))
* *(js/ts/python/dart/beam)* Support System.Array.BinarySearch and ResizeArray.BinarySearch (#5172) ([d332e7d4](https://github.com/fable-compiler/Fable/commit/d332e7d42c889f172bb9501f505292abf519752f))

### 🐞 Bug Fixes

* *(all)* Warn on duplicate names in erased unions (#5169) ([459166d2](https://github.com/fable-compiler/Fable/commit/459166d2500a963a3616d8b1a63e1d8585d61ec6))
* *(all)* Recompile inline users of a file with a signature (#5179) ([b383673d](https://github.com/fable-compiler/Fable/commit/b383673da61cfe3ca06416a624aaafbd732f876c))
* *(all)* Accept RegexOptions.NonBacktracking (#5178) ([a61ec8a1](https://github.com/fable-compiler/Fable/commit/a61ec8a1583830599a7ffb2dfb4d093e99902d4f))
* *(all)* Keep F# diagnostics for scripts on Windows (#5218) ([ce886964](https://github.com/fable-compiler/Fable/commit/ce886964cb4521dc4c01c8da089b97c9d9742814))
* *(beam)* Raise ArgumentNullException from nullArg ([0b8f77f9](https://github.com/fable-compiler/Fable/commit/0b8f77f9880bcbd9317272d9b0d89f8fe8ac0257))
* *(beam)* Keep parameter name in ArgumentException ([9e5d34f7](https://github.com/fable-compiler/Fable/commit/9e5d34f7b32cfdfb8b1adc93378895b26a5d69b9))
* *(js/ts)* Format DateTimeOffset in its own offset (#5171) ([04ddbd20](https://github.com/fable-compiler/Fable/commit/04ddbd2027e03f4cf7b0b22fe886fdabadf26d93))
* *(js/ts)* Support %o in sprintf and interpolated strings (#5175) ([e13e7b0f](https://github.com/fable-compiler/Fable/commit/e13e7b0fdc16d26793833c77a11d242ccc61109b))
* *(js/ts)* Zero-fill Array.zeroCreate for numeric types without a typed array (#5211) ([d96b6ab8](https://github.com/fable-compiler/Fable/commit/d96b6ab82f0181be4a379c806abcedde23f1359a))
* *(js/ts)* Throw on out-of-range string indexer (#5214) ([d5f1f8fd](https://github.com/fable-compiler/Fable/commit/d5f1f8fdfab535eaff5c492661d0178be1c4c76a))
* *(js/ts)* Parse numbers like .NET and raise its exception types (#5200) ([82e606e9](https://github.com/fable-compiler/Fable/commit/82e606e9f8567d9bdad743df1b5de6abbdda89b0))
* *(js/ts)* Honor NumberStyles when parsing floats (#5217) ([82b935f3](https://github.com/fable-compiler/Fable/commit/82b935f3859b36923e5e0eb26771f860eadbe525))
* *(js/ts/dart)* Float to small integer and char conversions (#5182) ([bb0faa79](https://github.com/fable-compiler/Fable/commit/bb0faa794080a04e7791d419b2fa4d2ad107c186))
* *(js/ts/python)* Compare ReferenceEquality types by ref (#5174) ([9c351626](https://github.com/fable-compiler/Fable/commit/9c3516268674b54aec2efae381cad920d4f15922))
* *(js/ts/python/dart/beam)* Raise typed exceptions from invalidArg and invalidOp ([60f2f5b9](https://github.com/fable-compiler/Fable/commit/60f2f5b9fa0e6a26af0f3b4f3cddc2496f075ba3))
* *(js/ts/python/dart/beam)* Align collection exception types with FSharp.Core (#5153) ([7d7ceb33](https://github.com/fable-compiler/Fable/commit/7d7ceb33afd85a25bf06dc703e9d4a471cbc3292))
* *(js/ts/python/dart/beam)* Add FSharp.Core's argument checks to collection functions (#5154) ([5185e654](https://github.com/fable-compiler/Fable/commit/5185e6547416384fe85fcb0b0c1cf267708879db))
* *(python/beam/rust)* Implicit DateTime to DateTimeOffset (#5173) ([401c881f](https://github.com/fable-compiler/Fable/commit/401c881f729494d06d20da9687e78f7315f5efb2))
* *(ts)* Annotate Fable.Core typed arrays with native TS types ([e35d06c3](https://github.com/fable-compiler/Fable/commit/e35d06c36ba8ce4ab6cce75d6b332b9dcd50d711))
* *(ts)* Give Uint8ClampedArray its own Fable.Core type ([f790bf53](https://github.com/fable-compiler/Fable/commit/f790bf534fa6a242c1a302c76512e07054f4feb2))

### ⚡ Performance Improvements

* *(js/ts)* Standard library combine numeric hash from snapshot of object instead of mapping (#5151) ([44495104](https://github.com/fable-compiler/Fable/commit/44495104b5c7ac65bfcea184d1305fd29f1db9b4))
* *(js/ts)* Standard library remove .map result array from record hash using snapshot (#5150) ([0ceb5e9e](https://github.com/fable-compiler/Fable/commit/0ceb5e9ec5b470d00295a5cea9ead1c621c7858e))
* *(js/ts)* Standard library one pass List.append builder (#5148) ([2ed9d6dd](https://github.com/fable-compiler/Fable/commit/2ed9d6dd0a372e5bcf53dfe24d786bf9b9256fd3))
* *(js/ts)* Cast erased option unwraps in TypeScript output (#5181) ([65cd419d](https://github.com/fable-compiler/Fable/commit/65cd419d78e4dbc2008f8a707d5298e390defbee))
* *(js/ts)* List node as a class with a shared empty node (#5185) ([187f8985](https://github.com/fable-compiler/Fable/commit/187f89852413186b52d4ecdde55e1be7cf736785))
* *(js/ts)* Compile isNull to a plain null check (#5186) ([71a0ad92](https://github.com/fable-compiler/Fable/commit/71a0ad92237586e9569fd1483f35c88f8477f478))
* *(js/ts)* Check array bounds only on undefined reads (#5188) ([435fc0bb](https://github.com/fable-compiler/Fable/commit/435fc0bb008ff2ab7c14a08c7218be94f4735029))
* *(js/ts)* Closure-free ref cells and out-arg value cells (#5189) ([91bca925](https://github.com/fable-compiler/Fable/commit/91bca925757356191c7e6e7a71cb3e8a1bc8d52d))
* *(js/ts)* Keep the curried original on its adapter (#5191) ([bfb4a2a4](https://github.com/fable-compiler/Fable/commit/bfb4a2a4e3bb1b5bd4491955a1e1cb90c14050b6))
* *(js/ts)* Walk arrays by index when enumerated as seq (#5192) ([d88621c3](https://github.com/fable-compiler/Fable/commit/d88621c3b9d6ce48a72dc09b86a6805f612ac185))
* *(js/ts)* Throw invalidArg and invalidOp at the call site (#5194) ([e6a742b1](https://github.com/fable-compiler/Fable/commit/e6a742b1ebda71342d4445705ea9198c2059ae90))
* *(js/ts)* Hash unions without allocating (#5195) ([2b66a5d2](https://github.com/fable-compiler/Fable/commit/2b66a5d2184f3a35f0d73fb397ab902e300ac4bd))
* *(js/ts)* Probe dictionary buckets without allocating (#5196) ([9517eafd](https://github.com/fable-compiler/Fable/commit/9517eafd93aa7b84061662a421b7a39a7269318b))
* *(js/ts)* Pass array literals to typed array constructors as plain arrays (#5209) ([cb7d6d6e](https://github.com/fable-compiler/Fable/commit/cb7d6d6e49bb43b83afe80477ea2d6d667be3f5b))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/2098f64a25e96385306ef19ed8c289f3b6c84db9..ce886964cb4521dc4c01c8da089b97c9d9742814)</small></strong>

## 5.23.0 - 2026-10-22

### 🚀 Features

* *(all)* Support suppressing warnings via `// fable-disable` comments (#4808) ([f4a1a8cd](https://github.com/fable-compiler/Fable/commit/f4a1a8cdae2e8ac81edbdc6eba36cc140234170b))
* *(all)* Warn on duplicate CompiledName on union cases ([2098f64a](https://github.com/fable-compiler/Fable/commit/2098f64a25e96385306ef19ed8c289f3b6c84db9))
* *(js/ts)* Map static Decimal conversion methods (#5129) ([cd63e57e](https://github.com/fable-compiler/Fable/commit/cd63e57e909393ab493a1d8bfedbea9a50a377c9))
* *(js/ts)* Support System.Diagnostics.Stopwatch (#5100) ([eb68225f](https://github.com/fable-compiler/Fable/commit/eb68225ff74d1b455765d99998faa6fd3be32383))
* *(js/ts)* Add `JSX.spread` for `JSX.create` props (#5141) ([28427d62](https://github.com/fable-compiler/Fable/commit/28427d621b4e256fdcda83dd8340ed6817e0e60c))
* *(js/ts)* Derive case tests for TypeScriptTaggedUnion cases sharing a tag (#5130) ([3b8a9e21](https://github.com/fable-compiler/Fable/commit/3b8a9e218d27a47074b894f4768466f74c5a0f8e))
* *(js/ts)* Support CaseTest on Erase union cases (#5131) ([8cc21077](https://github.com/fable-compiler/Fable/commit/8cc210773e7b30bcf1071388d603b5c115cccd85))
* *(js/ts)* Derive erased union tests from interfaces (#5133) ([3a295308](https://github.com/fable-compiler/Fable/commit/3a2953087fd6749f211263b049d94eafd289472d))

### 🐞 Bug Fixes

* *(all)* Kill --run process on SIGTERM everywhere (#5140) ([09158b05](https://github.com/fable-compiler/Fable/commit/09158b05acf4c35b54111f4f1d72b96930bce18e))
* *(js/ts)* Round decimals below 0.1 correctly ([fca4c408](https://github.com/fable-compiler/Fable/commit/fca4c408a64e33c58293f12869975e5b61bcb96a))
* *(js/ts)* Keep decimal zero scale without leading zeros ([3076b45a](https://github.com/fable-compiler/Fable/commit/3076b45acacf39b8c99ec57025560ad355ab74db))
* *(js/ts)* Hash decimals by value in collections ([32a69e0d](https://github.com/fable-compiler/Fable/commit/32a69e0d00f567c9a838307e9ed51b3b1d519473))
* *(js/ts)* Keep .NET decimal scale through arithmetic (#5126) ([bdf0a6c8](https://github.com/fable-compiler/Fable/commit/bdf0a6c8cb56151a5431b5e3703f7ee165b26dba))
* *(js/ts)* Warn on type test against Pojo class (#5128) ([798df101](https://github.com/fable-compiler/Fable/commit/798df10179576a28f602fad58e204881792a0aef))
* *(js/ts)* Accept decimal integers up to 2^96 ([c9feb339](https://github.com/fable-compiler/Fable/commit/c9feb339fb8a4e98bebf17b3facdc42ecd22d628))
* *(js/ts)* Align decimal conversion, parsing and G format ([6430cdac](https://github.com/fable-compiler/Fable/commit/6430cdacec34e6327434af649eb0c9427d65608c))
* *(js/ts)* Add missing Async and Task members, cancel timed-out StartChild, bind Async in task { } (#5097) ([d063630d](https://github.com/fable-compiler/Fable/commit/d063630d58d62db21603d45a6bf54b172378c66e))
* *(js/ts)* Respect maxDegreeOfParallelism and cancel on failure in Async.Parallel (#5098) ([5de3271d](https://github.com/fable-compiler/Fable/commit/5de3271d8b47f1752c4e74c010e4314cf40bbcbe))
* *(js/ts)* Inline interface cases of TypeScriptTaggedUnion (#5146) ([2be66611](https://github.com/fable-compiler/Fable/commit/2be66611d884cd564fa3f7b06fd4a015add1cefd))

### ⚡ Performance Improvements

* *(all)* Faster project cracking (#5136) ([ba042783](https://github.com/fable-compiler/Fable/commit/ba0427839107c157436479958898688952df05c3))
* *(all)* Disable .NET telemetry for dotnet build (#5137) ([e9ffc41e](https://github.com/fable-compiler/Fable/commit/e9ffc41e5f53df018d4c141b9bfaa51ca76e0be5))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/5ee8bbb832d9677ad702104ded8e00c09619393f..2098f64a25e96385306ef19ed8c289f3b6c84db9)</small></strong>

## 5.22.0 - 2026-10-21

### 🚀 Features

* *(js/ts)* Add CaseTest attribute for TypeScriptTaggedUnion cases that share a tag (#5076) ([5ee8bbb8](https://github.com/fable-compiler/Fable/commit/5ee8bbb832d9677ad702104ded8e00c09619393f))

### 🐞 Bug Fixes

* *(standalone)* Warn and skip plugins instead of throwing (#5114) ([021ab65c](https://github.com/fable-compiler/Fable/commit/021ab65c6d3adfe57cffb9f5ba6f595b034ac8bd))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/e33c57870454fea189a3eb33519f583a5003f8c3..5ee8bbb832d9677ad702104ded8e00c09619393f)</small></strong>

## 5.21.0 - 2026-10-16

### 🚀 Features

* *(js/ts/python/beam)* Support Async.TryCancelled (#5083) ([1643297d](https://github.com/fable-compiler/Fable/commit/1643297d9297fef536c8d10091d5b0d1fad77af7))

### 🐞 Bug Fixes

* *(all)* Recompile dependents on signature change in watch (#5084) ([87fc89f7](https://github.com/fable-compiler/Fable/commit/87fc89f75b6ad22fafec72b4a57415682b4059df))
* *(all)* Forward `--targetprofile` for precompile (#5085) ([50129598](https://github.com/fable-compiler/Fable/commit/50129598a13d4ab7a6e50ae1be0d9aa9d3c68ef8))
* *(beam)* Make lazy sequence wrappers process-portable (#5063) ([9e78a3b3](https://github.com/fable-compiler/Fable/commit/9e78a3b327ca78d01863bf19b18c543673633af7))
* *(js/ts)* Avoid full array copy in Encoding.GetString (#5069) ([e6b72ec7](https://github.com/fable-compiler/Fable/commit/e6b72ec73be454bd3b3233167542a65fc6553c8a))
* *(js/ts/python)* Preserve cancelled cleanup and generic unit callbacks (#5062) ([5dd6b497](https://github.com/fable-compiler/Fable/commit/5dd6b4979e79c8f7c4632cbfb5254d6cf0d2e8d2))
* *(python)* Settle cancelled tasks awaited by async workflows (#5064) ([52186937](https://github.com/fable-compiler/Fable/commit/5218693738defc8a4502d28c206e391b241f9fd8))
* *(python)* Preserve reusable replies and unit continuations (#5082) ([f19e2c56](https://github.com/fable-compiler/Fable/commit/f19e2c56566488dfeb48e71508bdb218aaa58582))
* *(python)* Emit widening integer casts (#5087) ([07989b16](https://github.com/fable-compiler/Fable/commit/07989b16214c4fcf8e33318fba1dd3f77df77cbb))
* *(rust)* Support inref struct unions (#5060) ([a3f27e0e](https://github.com/fable-compiler/Fable/commit/a3f27e0e8c149d6bfeb347ca4f4146ccfd8fb063))

### ⚡ Performance Improvements

* Crack project references in parallel (#5079) ([d42aa6b9](https://github.com/fable-compiler/Fable/commit/d42aa6b926ac531aba7069aea408009f96584ae5))
* Update inline expressions incrementally in watch mode (#5080) ([594d17b4](https://github.com/fable-compiler/Fable/commit/594d17b4b551ae33b5f2df5e4049611b9dd24bc2))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/a8661874d60694f0faad235adb7f760fed6f72a5..e33c57870454fea189a3eb33519f583a5003f8c3)</small></strong>

## 5.20.0 - 2026-10-12

### 🚀 Features

* *(php)* System.Environment (#4782) ([a8661874](https://github.com/fable-compiler/Fable/commit/a8661874d60694f0faad235adb7f760fed6f72a5))

### 🐞 Bug Fixes

* *(all)* Support implicit conversion to erased unions (#5058) ([5d15141e](https://github.com/fable-compiler/Fable/commit/5d15141e519c2f320ac3457805b2d157cbea086f))
* *(beam)* Preserve async cancellation and finalize resources once (#5057) ([617f7111](https://github.com/fable-compiler/Fable/commit/617f7111bf02f8536b321b4373bdffa7a0f7d633))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/148f989e1b37b3f6560c3dda615b6a3a8efffcb8..a8661874d60694f0faad235adb7f760fed6f72a5)</small></strong>

## 5.19.1 - 2026-10-12

### 🐞 Bug Fixes

* *(beam)* Disambiguate property accessors from ordinary methods (#5049) ([b30dc89d](https://github.com/fable-compiler/Fable/commit/b30dc89d0091c2bd1d9fd7a20042b7fbb4e5a3fa))
* *(beam)* Normalize exception messages and string split separators (#5053) ([f13a9e14](https://github.com/fable-compiler/Fable/commit/f13a9e1494d8bbde8e74bfbf9dfbc8bd051a157e))
* *(js/ts/python)* Synchronize cancellation registrations (#5036) ([07db576c](https://github.com/fable-compiler/Fable/commit/07db576c4ae16dcef9d1773ac4d6c70b2a223f0a))
* *(js/ts/python)* Preserve JS/TS generic unit arguments and Python unit continuations (#5037) ([e05bc752](https://github.com/fable-compiler/Fable/commit/e05bc752f1d8f16f08e2409a191d9c33463a1f04))
* *(js/ts/python)* Settle cancelled delays and finalizers once (#5038) ([a9802484](https://github.com/fable-compiler/Fable/commit/a9802484c8cdeadd5203123d76f42e375c1c3159))
* *(rust)* Fix tailcall elimination for members (#5051) ([4eb21772](https://github.com/fable-compiler/Fable/commit/4eb2177263f544ec354076da07d8a097d56c273e))
* *(rust)* Fix temporary struct locals type (#5052) ([17b36588](https://github.com/fable-compiler/Fable/commit/17b3658876a3bd776c4a0129ec3a4cddc9d7e05d))
* *(rust)* Add main function for no_std (#5054) ([10fdccc0](https://github.com/fable-compiler/Fable/commit/10fdccc04bb0e421643426d21dfcbd940e3e5a16))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/23bc5c54db51469431e6fdab713dfe1b6a3df019..148f989e1b37b3f6560c3dda615b6a3a8efffcb8)</small></strong>

## 5.19.0 - 2026-10-07

### 🚀 Features

* *(python)* Give System exceptions native Python bases (#5040) ([4ee31586](https://github.com/fable-compiler/Fable/commit/4ee31586fd88ed0708e218e7f170432baa33551e))

### 🐞 Bug Fixes

* *(beam)* Recognize boxed discriminated unions in type tests (#5033) ([dcfaa3d6](https://github.com/fable-compiler/Fable/commit/dcfaa3d6181f6789d0868e0bf9132ecdcdc76287))
* *(beam)* Prevent identifier collisions and atom overflow (#5017) ([b9ce2fdb](https://github.com/fable-compiler/Fable/commit/b9ce2fdb53fc86a615970f4828005ee3a490385f))
* *(python)* Share per-object locks and align StartChild timeouts (#5035) ([2da7144c](https://github.com/fable-compiler/Fable/commit/2da7144c68efded840fc6585c23d3a4e28e8e37f))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/aaf35f200be5bbc2698abe242f77b8de745e4337..23bc5c54db51469431e6fdab713dfe1b6a3df019)</small></strong>

## 5.18.0 - 2026-10-03

### 🚀 Features

* *(dart)* Add support for `System.Text.Rune` (#3860) (#4969) ([389edefb](https://github.com/fable-compiler/Fable/commit/389edefb5ed131ed14fea26a9aa04dde4f5c40cf))

### 🐞 Bug Fixes

* *(all)* Minor type const strings cleanup (#5029) ([9b69e5be](https://github.com/fable-compiler/Fable/commit/9b69e5be8a2cffc3cbcb3920bf9924b72ed385d6))
* *(beam)* Honor custom ToString in %O (#4994) ([58b79e0a](https://github.com/fable-compiler/Fable/commit/58b79e0a7c03c17aa4aa4981e59621d0559a9a0b))
* *(beam)* Support AggregateException (#4999) ([e2120e10](https://github.com/fable-compiler/Fable/commit/e2120e1084a259d4080a5943d209b1ddfc400f01))
* *(beam)* Preserve unmatched filtered exceptions (#5001) ([682b235b](https://github.com/fable-compiler/Fable/commit/682b235bbfdb81e1bccfac7a0ac4680d27448e65))
* *(beam)* Support integer Log2 (#5002) ([dc964762](https://github.com/fable-compiler/Fable/commit/dc964762b81c0f50de23113bf671050f544037df))
* *(beam)* Support DivRem ref arguments (#5003) ([902870b1](https://github.com/fable-compiler/Fable/commit/902870b15f46a90ecd034fb40d97e16de4a10713))
* *(beam)* Range-check integer parsing (#5005) ([d5696304](https://github.com/fable-compiler/Fable/commit/d56963043d6f24296d58fae34b4288cc950315ff))
* *(beam)* Check System.Convert integer conversions (#5006) ([3ebe4802](https://github.com/fable-compiler/Fable/commit/3ebe480256605e244795e9aa088bbee03347689d))
* *(beam)* Support Decimal bit constructors (#5007) ([dfecebc5](https://github.com/fable-compiler/Fable/commit/dfecebc59f41195ea75dc1f61bffca3c2d2cbfbf))
* *(beam)* Share cancellation state across processes (#5010) ([01eeded2](https://github.com/fable-compiler/Fable/commit/01eeded22f292e77c7c6c024de5d894d705fa09d))
* *(beam)* Close BigInteger API gaps (#5011) ([358548d8](https://github.com/fable-compiler/Fable/commit/358548d8c6d55c719b8bb24cccd2c91b27e4b6d4))
* *(beam)* Preserve array identity hashing (#5014) ([63a6f12a](https://github.com/fable-compiler/Fable/commit/63a6f12aa742e720d3040423c19707d77092e8bd))
* *(beam)* Eliminate unsupported expression placeholders (#5013) ([7b3d762d](https://github.com/fable-compiler/Fable/commit/7b3d762debe2b5ab4a15e27a83b211474a7ce3af))
* *(beam)* Preserve union collection ordering (#5016) ([67b63244](https://github.com/fable-compiler/Fable/commit/67b63244d3eb4f6aefb1a4d0684c4bca4dd9379d))
* *(js/python/dart)* Handle Rune in non-Rust builtin matches (#5024) ([79bed98d](https://github.com/fable-compiler/Fable/commit/79bed98dc175494e8ac19973c7c384303ded5c6d))
* *(python)* Import union cases for reflection (#5028) ([96325894](https://github.com/fable-compiler/Fable/commit/963258948a36119df1575493c45c9bc613d3a21f))
* *(python)* Avoid name collisions in nested tuple matches (#5027) ([ff71a8c7](https://github.com/fable-compiler/Fable/commit/ff71a8c7c87a5333ca0320a083a46c2fb7302029))
* *(rust)* Use common null storage (#4995) ([ae165dd0](https://github.com/fable-compiler/Fable/commit/ae165dd0cf7248e22c3520d1e00347d0713d0526))
* *(rust)* Add support for System.Text.Rune (#4997) ([bc367c0b](https://github.com/fable-compiler/Fable/commit/bc367c0bde0fa0b52db04d5ee9c52b983fd7ffac))
* *(rust)* Add missing Decimal members Abs, Sign, CopySign, GetTypeCode, FromOACurrency, ToOACurrency and tests (#4998) ([ec8d4c27](https://github.com/fable-compiler/Fable/commit/ec8d4c270683a6150389d77f7de6c22563c0079d))
* *(rust)* Add proper UnicodeCategory support (#5009) ([426892ec](https://github.com/fable-compiler/Fable/commit/426892ec00cfd847140e598860cb88a19addb8d9))
* *(rust)* Remove trailing comma from macro args (#5031) ([e6e9f54c](https://github.com/fable-compiler/Fable/commit/e6e9f54c905750a1bf78ec454bca7d83cdffb61e))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/2369fbd24fafe851544c1ed6eb54f0bfc2b75f36..aaf35f200be5bbc2698abe242f77b8de745e4337)</small></strong>

## 5.17.0 - 2026-09-25

### 🚀 Features

* *(dart)* Add `Async` runtime and `Future` interop for dart (#4978) ([b5a337d0](https://github.com/fable-compiler/Fable/commit/b5a337d0f71b2b1ae91516b8be8a65c7cadc9953))

### 🐞 Bug Fixes

* Retry MSBuild project cracking serially (#4991) ([b0c6129e](https://github.com/fable-compiler/Fable/commit/b0c6129e146318701bd723488af6cf8e3d4bdf9b))
* *(beam)* Preserve local spawn calls (#4992) ([70278ec6](https://github.com/fable-compiler/Fable/commit/70278ec636b7f948a6ba3d215b36a3974de89edc))
* *(dart)* Prefix file scope names shadowed by class members (#4982) ([ece7b071](https://github.com/fable-compiler/Fable/commit/ece7b0714eae18650124cad017b0bda4da74ebc8))
* *(js/ts)* Fix Dictionary.Remove and HashSet.Remove to remove empty buckets (#4985) ([aea61b56](https://github.com/fable-compiler/Fable/commit/aea61b562c461a9b383e805f06f68a3b21ed45c2))
* *(js/ts)* Clear custom System.Collections.IList implementations ([2369fbd2](https://github.com/fable-compiler/Fable/commit/2369fbd24fafe851544c1ed6eb54f0bfc2b75f36))
* *(python)* Keep the payload type when reading an erased union field (#4981) ([e0536ecd](https://github.com/fable-compiler/Fable/commit/e0536ecd9b9aeb12cc96c7a2ef2edde7089e2dd0))
* *(rust)* Less allocations when enumerating strings (#4970) ([5d62380c](https://github.com/fable-compiler/Fable/commit/5d62380cb30dc1080c6943445a256e27db6246f8))
* *(rust)* Remove reflection registration on boxing (#4983) ([50a37f78](https://github.com/fable-compiler/Fable/commit/50a37f78f31394d61349b09a025c1713529d8ec0))

### ⚡ Performance Improvements

* *(js/ts)* Faster `resizeArray.Clear()` in JS/TS ([32d85add](https://github.com/fable-compiler/Fable/commit/32d85add01422547dba03b15e0a0787d8afb031b))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/66efd10960c967660084db2b364e944d167897f4..2369fbd24fafe851544c1ed6eb54f0bfc2b75f36)</small></strong>

## 5.16.2 - 2026-09-12

### 🐞 Bug Fixes

* *(python)* Use the .NET range for Decimal.MaxValue and Decimal.MinValue (#4967) ([66efd109](https://github.com/fable-compiler/Fable/commit/66efd10960c967660084db2b364e944d167897f4))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/4a441b1926387a42db6a3a4294acd97b02760ca3..66efd10960c967660084db2b364e944d167897f4)</small></strong>

## 5.16.1 - 2026-09-11

### 🐞 Bug Fixes

* *(js/ts)* Keep the sign of negative decimals below 0.1 ([91d80f18](https://github.com/fable-compiler/Fable/commit/91d80f185fb38e4d23fd9e906037a14daab3e3b9))
* *(js/ts)* Respect the precision when formatting decimals below 0.1 ([1c02557e](https://github.com/fable-compiler/Fable/commit/1c02557efd113d8d30a922c74c3fc9d1e7168cfd))
* *(js/ts)* Omit the decimal sign when the rounded result is zero ([ef63087d](https://github.com/fable-compiler/Fable/commit/ef63087d97b61927763023c4b2e5bb16bcd64af2))
* *(python)* Preserve record field names in structured formatting (#4952) ([fbc162d6](https://github.com/fable-compiler/Fable/commit/fbc162d6912d62b9a75e73f8264814f6519b6194))
* *(python)* Support bytes() on generic and bool arrays (#4961) ([94b59294](https://github.com/fable-compiler/Fable/commit/94b59294b4749c1f871484b843604da81ceb71ad))
* *(python)* Parse uint64 values above Int64.MaxValue ([584d8ce4](https://github.com/fable-compiler/Fable/commit/584d8ce4f6d434df56195ed6d09d6336df1970d6))
* *(python)* Report DateTimeKind.Utc for DateTime.UtcNow ([4abf06ea](https://github.com/fable-compiler/Fable/commit/4abf06ea86186f64a15078fb19c6006cca0676b0))
* *(python)* Reflect an erased union as the type it erases to ([0f564c74](https://github.com/fable-compiler/Fable/commit/0f564c744e86096c779d0acea6d677bce6d56ee1))
* *(python)* Implement Decimal.GetBits and the bits constructors ([cf0c9305](https://github.com/fable-compiler/Fable/commit/cf0c9305759af17fde6dcd433618bbeaca5b60d0))
* *(python)* Round a float to .NET's precision when converting to decimal ([4a441b19](https://github.com/fable-compiler/Fable/commit/4a441b1926387a42db6a3a4294acd97b02760ca3))
* *(ts)* Declare the type parameter of a flexible-type overload ([6f1f1b8a](https://github.com/fable-compiler/Fable/commit/6f1f1b8afd9158743978720507ced5c4a8b2144f))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/c49d1ec5d1a491bfff65fe4bd6c71014cac9b321..4a441b1926387a42db6a3a4294acd97b02760ca3)</small></strong>

## 5.16.0 - 2026-09-08

### 🚀 Features

* Add Temporal dates and times (opt-in) (#4759) ([3e8f56f7](https://github.com/fable-compiler/Fable/commit/3e8f56f78345fbee8a4394c5452eb212264701f9))

### 🐞 Bug Fixes

* *(js/ts)* Match .NET for G, E and custom numeric formats ([6fb03090](https://github.com/fable-compiler/Fable/commit/6fb03090ce328b8c5d6a36422f120dd641aefe3a))
* *(js/ts)* Allow the E format specifier on Int64 and UInt64 ([c49d1ec5](https://github.com/fable-compiler/Fable/commit/c49d1ec5d1a491bfff65fe4bd6c71014cac9b321))
* *(python)* Build typed arrays from lists and sequences (#4944) ([5af37779](https://github.com/fable-compiler/Fable/commit/5af37779ce33c1e9036df7a9548830c4f914bdd5))
* *(rust)* Fix IEnumerable casting, interop and type testing (#4946) ([93c2df5b](https://github.com/fable-compiler/Fable/commit/93c2df5ba2b3316893dc85dc4fd746a09a07bf39))
* *(rust)* Restore missing bindings (#4947) ([2fb46a26](https://github.com/fable-compiler/Fable/commit/2fb46a269bc4827494cab878f6e3f0e1b4052035))
* *(ts)* Declare local function type params only reachable via constraints (#4943) ([8aa6d3b9](https://github.com/fable-compiler/Fable/commit/8aa6d3b9e9f3c1dc013d67406878ea93637ad74c))
* *(ts/python)* Erase byref from struct copy-and-update locals (#4945) ([19a6522e](https://github.com/fable-compiler/Fable/commit/19a6522ea517db53dabd5e221206849d382e1025))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/bf694309ae5dbc6bb546d9acc4d091f5e35fe330..c49d1ec5d1a491bfff65fe4bd6c71014cac9b321)</small></strong>

## 5.15.0 - 2026-09-03

### 🚀 Features

* *(all)* Quotations: DerivedPatterns, and captured locals as Value nodes (#4919) ([fae5093f](https://github.com/fable-compiler/Fable/commit/fae5093f2801195e865adf1acfaec63f38bbf973))
* *(python)* Support quotation derived patterns (#4928) ([f6d939a1](https://github.com/fable-compiler/Fable/commit/f6d939a14c67010cb6cc02c7994d6f56c7156dab))
* *(rust)* Observables, Events and IEnumerable (PR 6 of 7 Rust improvements) (#4789) ([20175eea](https://github.com/fable-compiler/Fable/commit/20175eea841adf14ed57c0068458fad591c8d5f4))
* *(rust)* System.Uri (PR 7 of 7 Rust improvements) (#4790) ([8a551bc9](https://github.com/fable-compiler/Fable/commit/8a551bc9b2433035fc704dffc639e5f031ca7593))

### 🐞 Bug Fixes

* Preserve project FSharp.Core reference (#4924) ([1289360a](https://github.com/fable-compiler/Fable/commit/1289360a11398387712df2769069b9c949659966))
* Report Fable's own logs from the Fable.Compiler API (#4923) ([0775c604](https://github.com/fable-compiler/Fable/commit/0775c604d319d230796da0d47817428b1da8fece))
* *(all)* Emit instance calls for virtual methods inherited from Object (#4926) ([2fb535a7](https://github.com/fable-compiler/Fable/commit/2fb535a7cd35cef501c56684f205e2dffa3c36e6))
* *(all)* Allow private inline functions to use private values (#4915) ([b0740ba9](https://github.com/fable-compiler/Fable/commit/b0740ba95859a80e7add07f21e2fc81a31c00853))
* *(python)* Emit Python names for float32 specials (#4938) ([b4c45a93](https://github.com/fable-compiler/Fable/commit/b4c45a93385f249a8586789037b0af18005786e9))
* *(python)* Compare nested options of different depth (#4940) ([5afa2948](https://github.com/fable-compiler/Fable/commit/5afa2948edd221b64aa14553509ba96028d064c5))
* *(rust)* Observables and Events cleanup (#4908) ([ca165045](https://github.com/fable-compiler/Fable/commit/ca165045703797f0558da4bc6e06cbea7af231de))
* *(rust)* Support `string` on a tuple (#4916) ([510c8a43](https://github.com/fable-compiler/Fable/commit/510c8a43c159ffb9d7d7bdc4e2ee16b84b80b28e))
* *(rust)* Decimal culture overloads, and mutables assigned in try/finally (#4918) ([58402471](https://github.com/fable-compiler/Fable/commit/584024712450d333193baddc239db977af05bd54))
* *(rust)* Let a string be enumerated (#4921) ([395c152b](https://github.com/fable-compiler/Fable/commit/395c152bd4ef0c26af7a4ff48ed44c728aa73d25))
* *(rust)* Async perf: stop the async runtime sleeping, and add Parallel (#4920) ([88135b90](https://github.com/fable-compiler/Fable/commit/88135b90382f63bd40d58dfc75c4f915cc4bb868))
* *(rust)* F# exceptions, non-exhaustive matches and obj type tests (#4917) ([28da1d76](https://github.com/fable-compiler/Fable/commit/28da1d764e63c39b96ca20e94d9a08786b3c9052))
* *(rust)* Cleanup AsyncBuilder and TaskBuilder (#4936) ([3e6bc9bd](https://github.com/fable-compiler/Fable/commit/3e6bc9bd4d4337e901cc748f35df2a5933f0ba55))
* *(rust)* Fix interface casting, move reflection into declarations (#4939) ([04299157](https://github.com/fable-compiler/Fable/commit/042991572969e1864a160b0a0145b1d59bc77236))
* *(rust)* Support reflection for no_std (#4941) ([bf694309](https://github.com/fable-compiler/Fable/commit/bf694309ae5dbc6bb546d9acc4d091f5e35fe330))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/b517d52df145ee30d1d3bd7e20fded1a9003ac54..bf694309ae5dbc6bb546d9acc4d091f5e35fe330)</small></strong>

## 5.14.1 - 2026-08-25

### 🐞 Bug Fixes

* *(all)* Find a core entity recorded under a facade assembly (#4903) ([60210b86](https://github.com/fable-compiler/Fable/commit/60210b860afa361d89fbefdaf622d7943b305bb6))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/67072a72e38377a51878d1ca81cd7e4f18ce7d6b..b517d52df145ee30d1d3bd7e20fded1a9003ac54)</small></strong>

## 5.14.0 - 2026-08-25

### 🏗️ Breaking changes

* *(standalone)* Reference a precompiled library (#4900) ([90359c31](https://github.com/fable-compiler/Fable/commit/90359c31341775c16a9aed08d093f58c1169b35e))

### 🚀 Features

* *(python)* Represent Int32 and Float64 as plain Python int and float (#4856) ([ca361ea3](https://github.com/fable-compiler/Fable/commit/ca361ea3edf81b8eb8fae56782a1447237aae655))

### 🐞 Bug Fixes

* *(all)* Invalidate cached project options when inputs change (#4879) ([aea3735b](https://github.com/fable-compiler/Fable/commit/aea3735b882493f17a0cba222a9550f943ed8f54))
* *(all)* Error on member reference from a source-less dll (#4894) ([065a88d8](https://github.com/fable-compiler/Fable/commit/065a88d87936307507b880c3b5cb667a56873a35))
* *(all)* Match entity refs across the precompiled boundary (#4895) ([96783631](https://github.com/fable-compiler/Fable/commit/96783631bcc9e706b3b9f17e053ba70166feb15f))
* *(all)* Say why an inline member's body could not be found (#4901) ([e5b0488e](https://github.com/fable-compiler/Fable/commit/e5b0488e0575b550f51971ef9d326a7c64c99084))
* *(beam)* Escape quotes and backslashes in quoted atoms (#4866) ([5d5231b3](https://github.com/fable-compiler/Fable/commit/5d5231b3ca73d3e6cb6918b802479759972e7fa5))
* *(beam)* Compile [<StringEnum>] cases to atoms instead of binaries (#4867) ([366919a7](https://github.com/fable-compiler/Fable/commit/366919a7118019d7f459944cfa7e621f9a7794fe))
* *(beam)* Parse ISO-8601 numeric zone offsets and compare dates by instant (#4868) ([bb3c86d7](https://github.com/fable-compiler/Fable/commit/bb3c86d7aac22553ad9addf2839382777a3b7276))
* *(python)* Keep original F# field names in record reflection (#4852) ([90c1798b](https://github.com/fable-compiler/Fable/commit/90c1798bfa516a2806c10e399fdbc8f13c362491))
* *(python)* Stop shipping build artifacts and ship the PEP 561 marker (#4857) ([03d40c97](https://github.com/fable-compiler/Fable/commit/03d40c970e3749ed8240a51d0b8c38246f13a0bb))
* *(python)* Derive DateTime "O" format from the value, not the host timezone (#4869) ([b3ec8b67](https://github.com/fable-compiler/Fable/commit/b3ec8b67c6e59d8ddd643ba0d25ef1817d2d822b))

### ⚡ Performance Improvements

* *(python)* Back int64 arrays with typed storage (#4864) ([78a5d479](https://github.com/fable-compiler/Fable/commit/78a5d479b5bff9927afb62824e3e75935e06d7a3))
* *(python)* Hash numbers without the safeHash detour (#4865) ([32b42b2a](https://github.com/fable-compiler/Fable/commit/32b42b2a2c3f1047ba730411c2ffcf5b2d3e3ecf))
* *(python)* Elide int32 normalizations that cannot change their argument (#4859) ([7e9cd96a](https://github.com/fable-compiler/Fable/commit/7e9cd96a77405db06d9999c5dab62dfc01a2516b))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/619d7afddbaf25108e819abaaa9d8a6503c457d6..67072a72e38377a51878d1ca81cd7e4f18ce7d6b)</small></strong>

## 5.13.0 - 2026-07-24

### 🐞 Bug Fixes

* *(all)* Eliminate dead bindings left by CE/inline lowering (#4837) ([9f694e97](https://github.com/fable-compiler/Fable/commit/9f694e970eed60418264cf4e05054ceae2bbe18e))
* *(beam)* Make reflection metadata agree with record/union codegen (#4849) ([ec6a3df0](https://github.com/fable-compiler/Fable/commit/ec6a3df0cd59d1211d0f35b29ae95dc9c656c4fb))
* *(js/ts)* Resolve generic params when reflecting erased union fields (#4851) ([619d7afd](https://github.com/fable-compiler/Fable/commit/619d7afddbaf25108e819abaaa9d8a6503c457d6))
* *(js/ts,python)* Inline Option/ValueOption combinators to avoid closures and allocations (#4836) ([61cac646](https://github.com/fable-compiler/Fable/commit/61cac646e6385d82247082dbb90a98b1646560de))
* *(python)* Honor custom Equals and GetHashCode in structural values (#4850) ([22ec1919](https://github.com/fable-compiler/Fable/commit/22ec19194799b89005dfad9353adfb248a4c40fc))

### ⚡ Performance Improvements

* *(all)* Lower constant ±1 step ranges to counted for-loops (#4838) ([ab28daec](https://github.com/fable-compiler/Fable/commit/ab28daecc7b35b4932829c9ffc838c1adb8a880f))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/b2ce30674d93152d9dac4331912fe06b62b8a0df..619d7afddbaf25108e819abaaa9d8a6503c457d6)</small></strong>

## 5.12.0 - 2026-07-22

### 🚀 Features

* *(beam)* Render %A in F# syntax instead of dumping Erlang terms (#4814) ([218e0c40](https://github.com/fable-compiler/Fable/commit/218e0c40aee0283bb8c9c74ab36ee0f912b50c51))

### 🐞 Bug Fixes

* *(beam)* Correct char-to-string conversion and console Unicode encoding (#4812) ([df8e01d6](https://github.com/fable-compiler/Fable/commit/df8e01d65a9aa1e4cdf853e3b209eb07c1d979c4))
* *(beam)* Isolate each top-level effect's variables in main/0 (#4815) ([8d708633](https://github.com/fable-compiler/Fable/commit/8d708633e0c0e48d227bf653e2cbf91e203bd539))
* *(beam)* Implement Async.AwaitTask (#4819) ([17cc3b6a](https://github.com/fable-compiler/Fable/commit/17cc3b6a1bc5935ea29835ae47a40667d5fc15ff))
* *(beam)* Keep the original stacktrace when an async error is re-raised (#4818) ([d7afa278](https://github.com/fable-compiler/Fable/commit/d7afa278e07b731c198ca5c53e2be1e4a860e984))
* *(beam)* Decode UTF-8 codepoints in ToCharArray and related String functions ([b2ce3067](https://github.com/fable-compiler/Fable/commit/b2ce30674d93152d9dac4331912fe06b62b8a0df))
* *(python)* Avoid UTF-8 boundary panic in integer parsing (#4825) ([8243a711](https://github.com/fable-compiler/Fable/commit/8243a711bce487c8509ceb00869199a6195a8b43))
* *(python)* Detect radix prefix after whitespace and sign (#4828) ([5ab1382b](https://github.com/fable-compiler/Fable/commit/5ab1382b7d3a45833965ad13b3795223f32e7758))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/2fc9c1415a9abcf729d920ca6c99732b3c894993..b2ce30674d93152d9dac4331912fe06b62b8a0df)</small></strong>

## 5.11.0 - 2026-07-17

### 🚀 Features

* *(dart)* Quotations (#4784) ([019a6ade](https://github.com/fable-compiler/Fable/commit/019a6adeb42b17de24f1d491f227ef56fa4d0cd4))

### 🐞 Bug Fixes

* *(python)* Make union case classes hashable again (#4805) ([63b80138](https://github.com/fable-compiler/Fable/commit/63b80138f0cd852b306d3985b31af2bf8ad6af71))
* *(python)* Make class declarations and references agree on type names (#4807) ([ae4b910b](https://github.com/fable-compiler/Fable/commit/ae4b910bd651a9be8b277690b3d617035d7ebbf2))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/7b2a262f6538f25b78feb70b0d4533a2bf298638..2fc9c1415a9abcf729d920ca6c99732b3c894993)</small></strong>

## 5.10.0 - 2026-07-16

### 🚀 Features

* *(beam)* Support `Environment.CurrentDirectory` and `GetEnvironmentVariable` (#4801) ([55b9d560](https://github.com/fable-compiler/Fable/commit/55b9d560f1d55f65af93293bc99fb92121ba4269))
* *(beam)* Support setting `Environment.CurrentDirectory` (#4783) ([7b2a262f](https://github.com/fable-compiler/Fable/commit/7b2a262f6538f25b78feb70b0d4533a2bf298638))
* *(rust)* Various codegen and runtime improvements (#4781) ([ae10cd2c](https://github.com/fable-compiler/Fable/commit/ae10cd2c41524a9d6f9670163a8889e1320ef43f))

    * Cast `bool` to integer types; support `**` via `.powf`
    * Add `Decimal.IsInteger/IsEvenInteger/IsOddInteger/IsCanonical`
    * Fix two-switch decision trees dispatching to the wrong target
    * Fix reference-typed match bindings panicking via `mem::zeroed`
    * Fix string and non-ident option pattern matches emitting invalid Rust
    `match` arms
    * Fix `Convert.ToXxx(bool)`
    * Fix `Char.ToUpper/ToLower` truncating multi-char case mappings
    * Fix `Random.nextDouble` panic message
    * Fix `Map.find/tryFind` panicking on reference-typed values

### 🐞 Bug Fixes

* *(all)* Skip translating unreachable branch of constant-condition if/then/else (#4799) ([53c06de1](https://github.com/fable-compiler/Fable/commit/53c06de1a1e21de7fbf99f416765fe1d0061fbff))
* *(python)* Make the assert_not_equal failure message describe the failure (#4778) ([721fb437](https://github.com/fable-compiler/Fable/commit/721fb437143afd66e095be28fc3349d9c0767b31))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/6568f35ece227fc30ce84111c8d2e975b09bac00..7b2a262f6538f25b78feb70b0d4533a2bf298638)</small></strong>

## 5.9.0 - 2026-07-15

### 🚀 Features

* *(js/ts)* Add `System.IO.Directory` support (Exists, CreateDirectory) (#4798) ([6568f35e](https://github.com/fable-compiler/Fable/commit/6568f35ece227fc30ce84111c8d2e975b09bac00))
* *(js/ts/python/beam)* Preserve member calls and pattern matches in quotations (#4780) ([55482e6b](https://github.com/fable-compiler/Fable/commit/55482e6b5e6306fd4dbaba5759024313cb26682a))

### 🐞 Bug Fixes

* *(beam)* Make Assert.AreEqual/NotEqual raise, and stop emitting reflection calls for erased types (#4775) ([d9711d4c](https://github.com/fable-compiler/Fable/commit/d9711d4c4586e38787bddf7cfa412e3388cb8ab9))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/c6455f4798e8eba6375ea90c8270dd3df11e0bd4..6568f35ece227fc30ce84111c8d2e975b09bac00)</small></strong>

## 5.8.1 - 2026-07-13

### 🐞 Bug Fixes

* *(beam)* Make F# reflection work on the Beam target (#4766) ([b15b280d](https://github.com/fable-compiler/Fable/commit/b15b280d9d5d1084786179d2eb292a2e916e8aee))
* *(beam)* Give sized integers .NET fixed-width semantics (#4769) ([2ed39630](https://github.com/fable-compiler/Fable/commit/2ed396305488efce793efbfca8e4671ada1793fd))
* *(beam)* Qualify Erlang module names by their OTP app (#4770) ([5516c8d8](https://github.com/fable-compiler/Fable/commit/5516c8d8991401e85b3ad08d7f9a6f76c3219ff2))
* *(beam)* Entry point argv and exit code, bigint from float, option reflection (#4772) ([ea915541](https://github.com/fable-compiler/Fable/commit/ea915541d0b07747cc1f08415c4d1f7525e065bd))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/a8d9bf5f0b7cc4560bb107963348e765695c22b6..c6455f4798e8eba6375ea90c8270dd3df11e0bd4)</small></strong>

## 5.8.0 - 2026-07-11

### 🚀 Features

* *(beam)* Implement Async.StartChild in fable_async runtime (#4760) ([eb2ad9a4](https://github.com/fable-compiler/Fable/commit/eb2ad9a483a6615f32be66b7cee0ba83cb93c77a))

### 🐞 Bug Fixes

* *(beam)* Order discriminated union comparison by declaration order (#4761) ([3597a582](https://github.com/fable-compiler/Fable/commit/3597a5829dbdf276ab9fef9d43e8be52b14e3c88))
* *(beam)* Preserve function-value identity for PhysicalEquality (#4762) ([727673f3](https://github.com/fable-compiler/Fable/commit/727673f343eba9e234dc122153ce50b96abe6b38))
* *(js/ts)* Don't drop unsupported `jsOptions` statements when inlining as POJO (#4754) ([4cbc44fc](https://github.com/fable-compiler/Fable/commit/4cbc44fc4219f34dc0c52752ea2b2049e82b410c))
* *(js/ts)* Async cancellation propagation and continuation double-resolve (#4746) ([c78a9a8e](https://github.com/fable-compiler/Fable/commit/c78a9a8ed20234feddf3375b61e91098f9261bee))
* *(js/ts)* Date arithmetic: PM parsing, AddMonths day clamp, AddYears offset (#4744) ([be0558eb](https://github.com/fable-compiler/Fable/commit/be0558ebe07f78f7a93ec0c34592d7c066b59fc7))
* *(js/ts)* Int64 non-decimal parsing and BitConverter .NET mismatches (#4748) ([2704d9c5](https://github.com/fable-compiler/Fable/commit/2704d9c5daab87eb1791c0ea1b6b8b06b987247c))
* *(python)* Propagate [<EntryPoint>] return value as process exit code (#4763) ([a8d9bf5f](https://github.com/fable-compiler/Fable/commit/a8d9bf5f0b7cc4560bb107963348e765695c22b6))

### ⚡ Performance Improvements

* *(python)* Avoid conversion-dunder hop in numeric fast paths (#4756) ([838eda53](https://github.com/fable-compiler/Fable/commit/838eda534e506e8e0e85b352cd60738e695f67b4))
* *(python)* Speed up array aggregates and generic storage in fable-library-core (#4755) ([e40a7dc4](https://github.com/fable-compiler/Fable/commit/e40a7dc4b63900a81ed04024611019b05ddec8ab))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/d6ae6bd3790b57b31941a118cdffaeb6a59155c3..a8d9bf5f0b7cc4560bb107963348e765695c22b6)</small></strong>

## 5.7.0 - 2026-07-09

### 🚀 Features

* Add `--noGitignore` flag to skip generating fable_modules/.gitignore (#4730) ([3742b950](https://github.com/fable-compiler/Fable/commit/3742b95070df0bd43abfe0c5a20609a790757651))

### 🐞 Bug Fixes

* MailboxProcessor dropping falsy messages and unit replies ([8299b2e7](https://github.com/fable-compiler/Fable/commit/8299b2e7f690e9136906653155883a08607aa4a4))
* *(all)* Include original exception message when loading a Fable plugin fails (#4739) ([659e73a4](https://github.com/fable-compiler/Fable/commit/659e73a4c59db397fb0821de371ea5c48731d505))
* *(all)* Add `Seq.enumerateTryWith` for try/with in seq, list, array comprehensions (#4750) ([448c90d7](https://github.com/fable-compiler/Fable/commit/448c90d7ccba80ee3d3c38432a2a1d1407f6dc69))
* *(beam)* EndsWith regression for empty pattern with non-ordinal comparison ([eee2ad3f](https://github.com/fable-compiler/Fable/commit/eee2ad3f09071fe3d924e3375f26897fd69753d2))
* *(js/ts)* Represent union cases with no fields as singletons ([3f6e618e](https://github.com/fable-compiler/Fable/commit/3f6e618eb33b7344437476dc5f2f7334a29662aa))
* *(js/ts)* Match .NET NaN semantics in JS comparison, min and max ([7e5106f9](https://github.com/fable-compiler/Fable/commit/7e5106f9d93cb55ae4aca4656868fa0c53493991))
* *(js/ts)* BigInteger byte-array corruption, checked conversions, gcd, log2 (#4743) ([f3cb7f2b](https://github.com/fable-compiler/Fable/commit/f3cb7f2bfc9e46e558763867d6c1ba323bcf281c))
* *(js/ts)* Observable/Event dropping null/undefined/unit values (#4742) ([75bff73b](https://github.com/fable-compiler/Fable/commit/75bff73be3743fe0af37f99c541b10f6978150f3))
* *(js/ts)* EndsWith regression for empty pattern with non-ordinal comparison ([7793ed7b](https://github.com/fable-compiler/Fable/commit/7793ed7b0fc1f33bf3da6c0ea31607e172726267))
* *(js/ts/python)* Quote strings with the %A format specifier (#4749) ([75321f3b](https://github.com/fable-compiler/Fable/commit/75321f3b2cb70ea345a0a45d6343cbb6e0de466f))
* *(python)* Accept native floats in fable-library float functions (#4724) ([ea4a9853](https://github.com/fable-compiler/Fable/commit/ea4a98531e1dc1c55b902bb00753018ae48a3de3))
* *(python)* Represent union cases with no fields as singletons ([0211b4cc](https://github.com/fable-compiler/Fable/commit/0211b4ccf19b4eb8ea4677a6734d7e691020cb68))
* *(python)* Emit forward reference for self-referencing static union members (#4752) ([452b85f2](https://github.com/fable-compiler/Fable/commit/452b85f26bcec34bfdc61405162948bf7d8810c0))
* *(python)* Match .NET NaN and signed-zero semantics in comparison, min and max ([383bb93c](https://github.com/fable-compiler/Fable/commit/383bb93ccd35e03dfaa1bbf897ef9ac83ae1ec95))
* *(python)* `LastIndexOf(value, startIndex)` off-by-one on inclusive boundary ([bad6bcac](https://github.com/fable-compiler/Fable/commit/bad6bcacf8d8d17337ae3bdb988da648f23c9640))
* *(python)* MailboxProcessor dropping unit replies ([8e83ebe3](https://github.com/fable-compiler/Fable/commit/8e83ebe3c676c02af2ff1c37199f5680d320cfb0))
* *(ts/js)* `Regex.Replace` count/substitutions and `Regex.Split` semantics (#4741) ([d6ae6bd3](https://github.com/fable-compiler/Fable/commit/d6ae6bd3790b57b31941a118cdffaeb6a59155c3))

### ⚡ Performance Improvements

* *(python)* Use native operators for int64/uint64 arithmetic (#4727) ([f062d668](https://github.com/fable-compiler/Fable/commit/f062d668f3514e5f43d5307e7504e7ca124efcce))
* *(python)* Rewrite hot Seq combinators as native Python generators (#4728) ([73e0eab9](https://github.com/fable-compiler/Fable/commit/73e0eab9c3071f44fd87da38658a8b73acfa3ccc))
* *(python)* Read union case fields directly instead of rebuilding Array (#4725) ([e4eaa80b](https://github.com/fable-compiler/Fable/commit/e4eaa80b1e9390abee0d2d53bcdb026a5633b7c6))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/7f915f1dd66b9a5fbbd56f858b07d39b98519b65..d6ae6bd3790b57b31941a118cdffaeb6a59155c3)</small></strong>

## 5.6.0 - 2026-07-05

### 🚀 Features

* *(all)* Allow `[<Emit>]` on StringEnum cases (#4711) ([0b1f61ee](https://github.com/fable-compiler/Fable/commit/0b1f61eef50d8225602ec4fd1fe641126302983a))
* *(js/ts)* Optimize `printfn` with constant string to `console.log` (#4718) ([2d6d083a](https://github.com/fable-compiler/Fable/commit/2d6d083a0ce552b9ccac5128977cc4390132010a))
* *(js/ts)* Add `Path.Combine` support ([b1b1e273](https://github.com/fable-compiler/Fable/commit/b1b1e273b25c2c50b29a901dc40ec9dd522e1bb1))
* *(js/ts)* Add `System.IO.Path` and `System.IO.File` API support ([ec99fac5](https://github.com/fable-compiler/Fable/commit/ec99fac5fd7a9428ee54f66f878ef4edad0904cb))
* *(js/ts/python)* Warn on duplicate attached member names (#4715) ([fd06aa64](https://github.com/fable-compiler/Fable/commit/fd06aa64c42b9ce28a1195f67bf88e50ca04644c))
* *(js/ts/python)* Add Environment and Console.Error support ([6e082f95](https://github.com/fable-compiler/Fable/commit/6e082f955140676da3388a43b55378ea4ad20f1c))
* *(py)* Add `Path.Combine` support ([4c901c65](https://github.com/fable-compiler/Fable/commit/4c901c6567e9144a9167c9bcb6c749a236076b3d))
* *(python)* Add `Directory.Exists`, `Directory.CreateDirectory` ([f4b4eabc](https://github.com/fable-compiler/Fable/commit/f4b4eabc846d20a91b390f73193d3f0276c70310))
* *(ts)* [<Pojo>] interfaces extend parent [<Pojo>] type (#4717) ([4f4243cd](https://github.com/fable-compiler/Fable/commit/4f4243cd26e3bd10048001500e99f1f7ee92e35a))

### 🐞 Bug Fixes

* Generate an error on erased union case typed as obj (#4710) ([bf2134d5](https://github.com/fable-compiler/Fable/commit/bf2134d5d3715de3025cbeb9e0f98763a2cfff3c))
* *(all)* Include return type in overload suffix for op_Implicit/op_Explicit (#4712) ([a6846010](https://github.com/fable-compiler/Fable/commit/a68460107bb640c04bf88edae935f018d364c9dd))
* *(js/ts)* DateTime.ToString() and %A are now consistent across all DateTimeKind values (#4714) ([de98b0e4](https://github.com/fable-compiler/Fable/commit/de98b0e466c8824b0ba8b941d20efae70d232abb))
* *(python)* Accept allowAccessToPrivateRepresentation in FSharpType.IsUnion/IsRecord/GetUnionCases (#4722) ([7f915f1d](https://github.com/fable-compiler/Fable/commit/7f915f1dd66b9a5fbbd56f858b07d39b98519b65))
* *(ts)* Strip byref annotation from compiler-generated copy-update locals (#4716) ([1e072ed2](https://github.com/fable-compiler/Fable/commit/1e072ed297ab9b8a4623a17bbc2be87af05f81fd))

### ⚡ Performance Improvements

* Split Fable.Transforms into per-target projects for faster incremental builds (#4720) ([260c962f](https://github.com/fable-compiler/Fable/commit/260c962fe754ab9810c2a977223720d2f78dca74))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/c977d78b39225a51c7bd051a1fe363ed0ccbe201..7f915f1dd66b9a5fbbd56f858b07d39b98519b65)</small></strong>

## 5.5.0 - 2026-06-30

### 🚀 Features

* *(all)* Add `Compiler.is*` target detection flags for conditional branching (#4692) ([621dea31](https://github.com/fable-compiler/Fable/commit/621dea31daaef6a9dcf8a2ac5ceb144a063bb873))
* *(js/ts)* Map task { } to Promise<T> ([97f54d36](https://github.com/fable-compiler/Fable/commit/97f54d3692e5ba881c249b289c20b4fad5ac27e2))
* *(js/ts/python/beam)* Add support for `Async.AwaitEvent` (#4693) ([71c98179](https://github.com/fable-compiler/Fable/commit/71c981792b6ff99cd417bb2e70a13a9d55ed72cf))

### 🐞 Bug Fixes

* *(all)* Pass raw value for optional arguments of native bindings (#4688) ([a4c75483](https://github.com/fable-compiler/Fable/commit/a4c7548313fcbefc0ff0eddc7a95d8d0599d68a6))
* *(all)* Support .NET format specifiers and alignment in interpolated strings (#4695) ([7c50a3af](https://github.com/fable-compiler/Fable/commit/7c50a3af39aee935ce318f44e04247da32b33f0f))
* *(all)* Error on inline function referencing private value (#4701) ([cea6806e](https://github.com/fable-compiler/Fable/commit/cea6806ea388e73cf42fb673960f7862bb497fc2))
* *(beam)* Support module-level mutable variables via process dictionary (#4676) ([535b9af0](https://github.com/fable-compiler/Fable/commit/535b9af06969bcd7bdf118bdfb633ccadd5e4177))
* *(beam)* Namespace module-level mutable state keys by module (#4683) ([1ec28ab1](https://github.com/fable-compiler/Fable/commit/1ec28ab10923623eaf04b90bf8ffbeb54469d454))
* *(js)* Respect StringComparison in String.IndexOf/LastIndexOf (#4681) ([7cb92d52](https://github.com/fable-compiler/Fable/commit/7cb92d522e5dc8dfe51351565504c59a94c2f408))
* *(js/ts)* Implicit DateTime to DateTimeOffset conversion (#4697) ([fcbd9b91](https://github.com/fable-compiler/Fable/commit/fcbd9b91397a41226df4bed25c1bd1f0667efb64))
* *(js/ts)* Int list is not a union type (#4698) ([ecbecbe7](https://github.com/fable-compiler/Fable/commit/ecbecbe756610fd83a621c005e97eda92bbc332a))
* *(js/ts)* Hoist emitJsStatement imports with trailing comments (#4702) ([e820eb72](https://github.com/fable-compiler/Fable/commit/e820eb7239b2ffe0f2cb4bf3e6c040a1c7dca57f))
* *(js/ts)* Uncurry mutable module value alias calls (#4703) ([0de0d218](https://github.com/fable-compiler/Fable/commit/0de0d2187a68db0ac35bd2546dd98eb1c67397e5))
* *(js/ts)* Pass TypeInfo to getRecordFields to handle None fields in anonymous records (#4704) ([c977d78b](https://github.com/fable-compiler/Fable/commit/c977d78b39225a51c7bd051a1fe363ed0ccbe201))
* *(js/ts/python)* Drop allowAccessToPrivateRepresentation arg from reflection calls (#4689) ([ec3cded7](https://github.com/fable-compiler/Fable/commit/ec3cded78cc98dc740ce978d3bb078f2603f4846))
* *(python)* Fix task while loop stack overflow ([fdb0ec37](https://github.com/fable-compiler/Fable/commit/fdb0ec375e4464117470a528e427ee3df174f62a))
* *(ts)* Use declared type-param names in object expression generic methods (#4685) ([1c3e7d99](https://github.com/fable-compiler/Fable/commit/1c3e7d99653c7119c615b6dfd095a45e36add5b3))
* *(ts)* Use signature type-param names when implementing generic interface methods (#4686) ([03e5deee](https://github.com/fable-compiler/Fable/commit/03e5deeedaa35be2974f40e439e520526cf4c1ba))
* *(ts)* Bound enum-constrained type parameters with `extends number` (#4687) ([15daf624](https://github.com/fable-compiler/Fable/commit/15daf6245212ddb8b7ac6296631381711e34c98d))
* *(ts)* Widen isEnumDefined value parameter to accept any value (#4690) ([0d6498dd](https://github.com/fable-compiler/Fable/commit/0d6498ddf65e0e18918690633da23b04b78479f6))
* *(ts)* Keep enclosing type parameters in scope for nested members (#4691) ([f5723a2d](https://github.com/fable-compiler/Fable/commit/f5723a2d008408e1bca140256a452ac556c69c00))
* *(ts)* Re-declare class type params on generic static attached members (#4696) ([2da50780](https://github.com/fable-compiler/Fable/commit/2da50780b8254cfad05f3a645780f60999cae4ee))
* *(ts)* Filter class type params from attached let-binding methods (#4700) ([d3a6a1dd](https://github.com/fable-compiler/Fable/commit/d3a6a1dd09066b25d876e28446d70fea58162abd))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/c9b3ee2429a4688946c1936e27df730837428070..c977d78b39225a51c7bd051a1fe363ed0ccbe201)</small></strong>

## 5.4.0 - 2026-06-24

### 🚀 Features

* *(all)* Support Exception.InnerException across all targets (#4677) ([c9b3ee24](https://github.com/fable-compiler/Fable/commit/c9b3ee2429a4688946c1936e27df730837428070))

### 🐞 Bug Fixes

* *(beam)* Make immutable class instances process-portable (#4670) ([182eebef](https://github.com/fable-compiler/Fable/commit/182eebefacb58b7c72270c8d651936f87c3cbbcc))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/477b8c693d948f74d8d2d5c38ac4d8e1f9287a51..c9b3ee2429a4688946c1936e27df730837428070)</small></strong>

## 5.3.0 - 2026-06-16

### 🚀 Features

* *(beam)* Add !^ erased-cast operator to BeamInterop (#4659) ([206776b](https://github.com/fable-compiler/Fable/commit/206776bfcc7068f9953bf6e70aafcc24c4082248))

### 🐞 Bug Fixes

* Add type specifiers to interpolated strings (#4646) ([512ae4d](https://github.com/fable-compiler/Fable/commit/512ae4d1901d6ed3c4c10bb5b4f99e73c49a2056))
* *(all)* Align `invalidArg` error message with .NET format (#4662) ([e672eb7](https://github.com/fable-compiler/Fable/commit/e672eb7ff6c38e15bada7520142024456b0dbb61))
* *(beam)* Preserve element type through Option.Value for interface dispatch (#4661) ([e5521b6](https://github.com/fable-compiler/Fable/commit/e5521b63f70ea25c3b42447ef4327f95245002da))
* *(python)* Emit wildcard default for union or-patterns (#4649) (#4653) ([c96f0ec](https://github.com/fable-compiler/Fable/commit/c96f0ecfe40d6be0fe8d95766ba279c3be4f6f7b))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/15eb83ed36657f75073fb0e1b4cac677e24fc9bb..477b8c693d948f74d8d2d5c38ac4d8e1f9287a51)</small></strong>

## 5.2.0 - 2026-06-10

### 🚀 Features

* *(beam)* Support Erlang/BEAM target in standalone compiler (#4644) ([30310e4](https://github.com/fable-compiler/Fable/commit/30310e4f915443524cf5f2c1b326840ee556c7ae))

### 🐞 Bug Fixes

* *(beam)* Collapse array-literal process-dict ref round-trips in FFI/Emit calls (#4626) ([234ee08](https://github.com/fable-compiler/Fable/commit/234ee0846cf848dbad18d409c341755ad8d11da7))
* *(beam)* Make Emit $N substitution a single left-to-right pass (#4631) ([48af8db](https://github.com/fable-compiler/Fable/commit/48af8dba6a92d91115505c62f6a51c6aaa88ac19))
* *(js/ts)* Throw an error when trying to set non-property memeber inside of `jsOptions` (#4624) ([2d9673f](https://github.com/fable-compiler/Fable/commit/2d9673fb609f6ae3273576c913929e0f601d8f5d))
* *(js/ts)* Reject JS-permissive date strings that .NET TryParse rejects (#4588) ([09003de](https://github.com/fable-compiler/Fable/commit/09003de8bc72e4f73281828d905d49aab7db3f55))
* *(js/ts)* Make Exception.ToString() return the message instead of "Exception" (#4635) ([4c36f76](https://github.com/fable-compiler/Fable/commit/4c36f761bd378da800e30657c58355bd5324a653))
* *(python)* Avoid union case field name collision with Union.name (#4647) ([ff5df24](https://github.com/fable-compiler/Fable/commit/ff5df24191a1b3aef5c86efa25f87fa69b3462d9))
* *(python)* Make [<AttachMembers>] union static members work (#4634) (#4636) ([15eb83e](https://github.com/fable-compiler/Fable/commit/15eb83ed36657f75073fb0e1b4cac677e24fc9bb))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/63bcd3d90f37cb3934edcc59b5f54f49ffab3896..15eb83ed36657f75073fb0e1b4cac677e24fc9bb)</small></strong>

## 5.1.0 - 2026-05-28

### 🚀 Features

* *(js/ts/python)* Add missing standard DateTime format specifiers for JS/TS and Python (#4547) ([90f5eb7](https://github.com/fable-compiler/Fable/commit/90f5eb7f61710bc679f6fdec30ff5d864984ac08))
* *(js/ts/python)* Add missing StringBuilder.Append overloads for numeric types (#4568) ([b402c30](https://github.com/fable-compiler/Fable/commit/b402c30d04bfca8644314ba4b21894abfff6a713))

### 🐞 Bug Fixes

* Check MSBuild exit code instead of stderr for project cracker failure detection (#4564) ([914a616](https://github.com/fable-compiler/Fable/commit/914a61665f0a264bf04da6c7bce6fb3cc87eab4c))
* [JS/TS] Fix DatetimeOffset.ToString("s") (#4596) ([3ce6f3f](https://github.com/fable-compiler/Fable/commit/3ce6f3fd88cc7f67e34e2bbc311e722c55ffbf45))
* [Rust] Update hashing and datetime tests (#4613) ([9d39037](https://github.com/fable-compiler/Fable/commit/9d390376fd2c81f76fde70c522b59f61a9c9175d))
* *(all)* Duplicate LetRec bindings during inline expansion (#4592) ([62612a5](https://github.com/fable-compiler/Fable/commit/62612a5bb42644934b7573b7cf8f9db930c5dc37))
* *(all)* Forward --pathmap: option to FCS so CallerFilePath respects (PathMap) (#4585) ([764c383](https://github.com/fable-compiler/Fable/commit/764c3838bc7057e119435ddeb12febc5c171d838))
* *(all)* Fix super call in multi-level generic class hierarchy using wrong mangled name (#4414) ([db1d4d2](https://github.com/fable-compiler/Fable/commit/db1d4d2e8cdbb9d5a16856c91192c1f0fab3f783))
* *(beam)* Handle string binaries in Seq enumerator (#4591) ([6e78058](https://github.com/fable-compiler/Fable/commit/6e780589b5dba114ffe2238c973f26e329e048aa))
* *(js/ts)* Fix JSX props with long string values causing compile error (fixes #3839) (#4545) ([d828a46](https://github.com/fable-compiler/Fable/commit/d828a461797e3f33bf4ab99b46030d16b29771e6))
* *(js/ts)* Fix datetime custom format off by one year (#4558) ([83bdbb5](https://github.com/fable-compiler/Fable/commit/83bdbb5b34e70eae203831a3a442d477d15911e1))
* *(js/ts)* Hex format specifier uses no padding unless precision is specified (#4603) ([ba9857a](https://github.com/fable-compiler/Fable/commit/ba9857a4dcbf7ab1f936241f6619fda43e039040))
* *(js/ts)* Fix Decimal.GetBits returning incorrect mantissa after round arithmetic result (#4561) ([345bcd4](https://github.com/fable-compiler/Fable/commit/345bcd4b99417b304c71059966126fad74cf3a97))
* *(js/ts)* Fix G/g format specifier corrupting exponential notation when trimming trailing zeros (#4587) ([773c098](https://github.com/fable-compiler/Fable/commit/773c098a8f7ac7e8db1d4e490dec1294a80321ee))
* *(js/ts)* Add support for `match` clauses in `JSX.create` (#4620) ([616edca](https://github.com/fable-compiler/Fable/commit/616edca568890549ff81cfa18ab32ca0b807c8eb))
* *(js/ts)* Don't spread last arg in String.Concat call (#4621) ([3de580e](https://github.com/fable-compiler/Fable/commit/3de580e4447ed0090a79648caa8f1e5003bac91d))
* *(js/ts)* Inline AttachMembers members at call sites (#4622) ([63bcd3d](https://github.com/fable-compiler/Fable/commit/63bcd3d90f37cb3934edcc59b5f54f49ffab3896))
* *(js/ts/python)* Fix FSharpOption not recognized as union type in F# reflection (#4529) ([d78a37d](https://github.com/fable-compiler/Fable/commit/d78a37db9f4c25eb51fac8afcd320b4ea36c60a7))
* *(python)* Fix regex lookbehind patterns being incorrectly converted (#4560) ([4ce5cd7](https://github.com/fable-compiler/Fable/commit/4ce5cd7b14a533aa3a08fe14c108ec30d662623f))
* *(python)* Avoid duplicate captured argument in hoisted guards (#4610) (#4611) ([90aec48](https://github.com/fable-compiler/Fable/commit/90aec483296d26549aedf9eaf46f0825d70a4022))
* *(ts)* Enforce browser-only compatibility in fable-library-ts tsconfig (#4563) ([10c81c1](https://github.com/fable-compiler/Fable/commit/10c81c1361208eb61f5fa78c6704e6fccc068fb1))

<strong><small>[View changes on Github](https://github.com/fable-compiler/Fable/compare/b471dc16fc3b5132af77b5974d1669c9b8220cca..63bcd3d90f37cb3934edcc59b5f54f49ffab3896)</small></strong>

## 5.0.0 - 2026-04-21

### Fixed

* [Python] Fix derived classes of generic abstract classes not being instantiable due to mismatched mangled method names between abstract stubs and overrides (by @dbrattli)
* [Dart/Rust] Fix `ResizeArray` reference equality (by @ncave)
* [JS/TS/Python/Beam] Fix `ResizeArray` (`System.Collections.Generic.List`) equality to use reference equality instead of structural equality (fixes #3718)
* [Beam] Fix `List.Cons` call replacement and test (by @ncave)
* [Beam/Dart/Python/TypeScript] Fix `Array.Equals` to use reference equality instead of structural equality (by @ncave)
* [Dart/Python/TypeScript/Rust] Fix `Seq.foldBack2` for sequences with different lengths (by @ncave)
* [All] Fix missing `HashSet` implementations and tests (by @ncave)
* [Rust] Fix `Array/HashMap/HashSet` internal representation (by @ncave)
* [Rust] Fix F# classes reference equality semantics (by @ncave)
* [Python] Fix missing `Array` module implementations and tests (by @ncave)
* [Python] Fix object expressions implementing interfaces with `[<CLIEvent>]` members no longer produce unimplementable abstract Protocol members (fixes #3039)
* [Python] Fix `DateTime.TryParse` incorrectly assigning `DateTimeKind.Local` to naive datetime strings (should be `DateTimeKind.Unspecified`) (fixes #3654)
* [JS/TS] Fix `String.Contains` ignoring `StringComparison` argument (second argument was silently discarded)
* [Python] Fix `String.Contains` ignoring `StringComparison` argument (second argument was silently discarded)
* [All] Fix `--noRestore` not skipping MSBuildCracker restores (by @ randrag)

## 5.0.0-rc.13 - 2026-04-07

### Added

* [Python/Beam] Add F# quotation support — construction, pattern matching, and evaluation via `LeafExpressionConverter.EvaluateQuotation` (by @dbrattli)
* [JS/TS] Add F# quotation support — construction, pattern matching, and evaluation (by @OnurGumus)
* [All] Add support for `Guid.CreateVersion7()` and `Guid.CreateVersion7(DateTimeOffset)` (by @OnurGumus)
* [All] Add missing `Array`, `List`, and `Seq` random choice/shuffle/sample members and tests (by @ncave)
* [Dart/Rust] Add missing `System.Random` implementations and tests (by @ncave)
* [Beam] Implement missing DateTimeOffset members, add DateOnly and TimeOnly support (by @dbrattli)

### Fixed

* [Python] Remove `python-dateutil` dependency from fable-library; use stdlib `datetime.fromisoformat` with `strptime` fallback
* [All] Fix unnecessary object allocations during AST traversal when visiting `Import` expressions (by Repo Assist)
* [Beam] Fix `System.Random.Next(0)` implementation (by @ncave)
* [Python] Fix `System.Random` seeded implementation  (by @ncave)
* [Beam] Fix `System.Random` seeded implementation to use per-instance state (by @dbrattli)
* [Dart] Fix `Array.compareWith` comparing lengths before elements, producing wrong results for arrays with common prefixes (fixes #2961)
* [Python] Fix unsafe option unwrapping in `DateTimeOffset.get_Offset` and regex replacements (by @dbrattli)
* [All] Replace unsafe option `.Value` unwrapping with safe alternatives in Python/Replacements.fs and Rust/Fable2Rust.fs (code scanning alerts IONIDE-006)
* [All] Add `[<return: Struct>]` to partial active patterns in Dart and Rust targets to reduce allocations (code scanning alerts IONIDE-009)
* [JS/TS] Fix `Guid` to use cryptographically strong random values (by @ncave)
* [Python] Fix `DateTimeOffset` millisecond constructor and property (by @ncave)
* [Python] Implement missing `DateTimeOffset` members and fix equality/comparison to use UTC-normalized instants (by @dbrattli)
* [Python] Add `DateOnly` and `TimeOnly` support (by @dbrattli)
* [Python] Fix `String.IndexOf`/`LastIndexOf` with `StringComparison` argument emitting it as a start-index instead of a compile error (by @repo-assist)
* [Beam] Fix `String.IndexOf`/`LastIndexOf` with `StringComparison` argument incorrectly treating the enum value as a start index
* [JS/TS/Python] Fix `Async.StartChild` with timeout always timing out even when the computation finishes before the deadline (fixes #4481) (by @MangelMaxime)

## 5.0.0-rc.12 - 2026-03-31

### Fixed

* [Dart] Enable explicit variable typing for more data types (by @ncave)
* [Dart] Fix tests for `round`, `sign`, `truncate`, `log`, `log2`, `log10`, `pow`, `DivRem`, `Min`, `Max`, `Clamp`, `MinMagnitude`, `MaxMagnitude`, `cosh`, `sinh`, `tanh`, and float `Parse` (by @ncave)
* [Python] Add `Math.DivRem` support for int, int64, and bigint (by @dbrattli)
* [Python] Fix modulo with negative numbers using Python floored semantics instead of .NET truncated semantics for bigint (fixes #4462) (by @dbrattli)
* [Beam] Fix `System.String.Concat` with 4+ arguments not being supported (by @dbrattli)
* [TS/Python] Fix thisArg type for overloads in structs (#4453) (by @ncave)
* [TS/Python] Fix invalid `this` argument type in structs (#4453) (by @ncave)
* [JS/TS] Fix `N` format specifier (`ToString("N0")`, `String.Format("{0:N0}", ...)`) producing a trailing dot when precision is 0 (fix #2582) (by @MangelMaxime)
* [JS/TS] Fix `C0` and `P0` format specifiers producing trailing dot (e.g., `"¤1,000."` → `"¤1,000"`) (by @MangelMaxime)
* [All] Fix captured side-effect-free values (e.g. empty ResizeArray) being incorrectly inlined into object expression getters in release mode, causing a new instance to be created on each getter call (fixes #3779) (by @MangelMaxime)
* [Python] Fix missing `await` on else branch of ternary expressions in async closures (by @dbrattli)
* [Beam] Fix `|> ignore` on cross-module Emit calls generating variable bindings that shadow Emit case-clause variables (by @dbrattli)
* [Beam] Fix `containsIdentRef` not checking `Call` ThisArg (by @dbrattli)
* [JS/TS] `StringEnum` now respect `CompiledValue` and `CompiledName` (by @shayanhabibi)
* [JS/TS] Fix invalid syntax emitted when negating negative literals (fix #4251) (by @MangelMaxime)
* [Rust] Fix negative counting in CallInfo.GenericArgs (by @ncave)
* [Rust] Fix inline bindings and captured idents tracking (by @ncave)
* [Rust] Fix `return!` in async computation expressions so inner async workflows are returned and awaited correctly (by @mizzle-mo)
* [JS/TS] Improve `Regex.Escape` and `Regex.Unescape` handling (by @MangelMaxime)
* [All] Fix allow plugins to target .NET6 target framework (by @MangelMaxime)
* [Python] Fix function references passed as arguments inside tail-call optimised functions gaining unnecessary default parameters for outer TCO variables they don't reference (fix #3877)
* [TS] Fix abstract instance methods not emitted in TypeScript when class uses `[<AttachMembers>]` (fixes #3506) (by @MangelMaxime)
* [JS/TS] Fix `Unchecked.defaultof<'T>` for struct types with fields returning `undefined` instead of zero-initialized values (by @MangelMaxime)
* [JS/TS] Fixed quotation for union string cases (by @MangelMaxime)
* [Python] Fix `Unchecked.defaultof<'T>` for struct types with fields returning incorrect values instead of zero-initialized instances (by @MangelMaxime)
* [Python] Fix `Unchecked.defaultof<char>` returning `""` (empty string) instead of `"\u0000"` (null character) (by @MangelMaxime)
* [Python] Improve `Unchecked.defaultof<_>` for declared entities (by @MangelMaxime)

## 5.0.0-rc.11 - 2026-03-20

### Added

[All] Add support for `[<InlineIfLambda>]` (by @MangelMaxime)

## 5.0.0-rc.10 - 2026-03-19

### Fixed

* [JS/TS] Fix `Array.zeroCreate` producing `null` for user-defined struct (value type) elements instead of a default-initialized instance (by @MangelMaxime)
* [All] Fix interpolated string holes missing format specifiers in State.fs and Python/Replacements.fs (code scanning alerts 1144, 1145, 1512)
* [Rust] Replace unsafe `.IsSome && .Value` option pattern with `Option.exists` in Fable2Rust.fs (code scanning alert 1125)
* [JS/TS] Fix `Unchecked.defaultof<char>` being emitted as `null` instead of `'\0'` (by @MangelMaxime)
* [JS/TS] Fix `static val mutable` fields declared with `[<DefaultValue>]` not being zero-initialized (fix #2739) (by @MangelMaxime)
* [JS/TS/Python] Fix record/struct types augmented with `static let` or `static member val` generating extra constructor parameters for each static field, causing constructor arguments to be assigned to wrong slots (by @MangelMaxime)
* [TS] Annotate `System.Collections.Generic.IList<T>` as `MutableArray<T>` (by @MangelMaxime)
* [JS/TS] Fix `ResizeArray` index getter/setter not throwing `IndexOutOfRangeException` when index is out of bounds (fix #3812) (by @MangelMaxime)
* [Beam] Fix unused term warning in try/catch when exception variable is not referenced (by @dbrattli)
* [Beam] Fix "no effect" warning for pure BIF calls (`self/0`, `node/0`) in non-final block positions (by @dbrattli)
* [Beam] Fix `reraise()` generating unbound `MatchValue` variable — use raw Erlang reason variable for re-throw (by @dbrattli)
* [Beam] Fix `Erlang.receive<'T>()` resolving to timeout overload due to F# unit argument (by @dbrattli)
* [JS/TS] Generate comments for members in class decorated with `[<AttachMembers>]` (by @MangelMaxime)
* [Beam] Fix `[<ImportAll>]` generating invalid `module:*()` Erlang code when binding is used as a value (by @dbrattli)
* [Beam] Fix string slicing and `Substring` with compound expressions producing wrong `binary:part` length due to missing parentheses in emitted Erlang (by @dbrattli)
* [Beam] Fix non-ASCII characters in string literals being truncated to single bytes — emit `<<"..."/utf8>>` instead of `<<"...">>` (by @dbrattli)
* [Beam] Fix `Emit` expressions with `case` leaking variables into surrounding scope — auto-wrap in IIFE for scope isolation (by @dbrattli)

## 5.0.0-rc.10 - 2026-03-10

### Added

* [Beam] Support `[<ImportAll>]` + `[<Erase>]` interface pattern for typed FFI bindings (by @dbrattli)

### Fixed

* [Beam] Fix dropped top-level side effects — multiple `ActionDeclaration` `main/0` functions are now merged (by @dbrattli)
* [Beam] Fix `%%` escape in string interpolation producing double `%` instead of single (by @dbrattli)
* [Beam] Fix double-quoted atoms for uppercase `CompiledName` on DU cases (e.g. `''EXIT''` → `'EXIT'`) (by @dbrattli)
* [Beam] Fix cross-project imports producing self-recursive calls when source files share the same name (by @dbrattli)
* [Beam] Support `Type.GetGenericArguments` and `Type.GetInterface` for reflection (by @dbrattli)
* [TS] Correctly resolve type references for `TypeScriptTaggedUnion` (by @MangelMaxime and @jrwone0)
* [Python] Fix `nonlocal`/`global` declarations generated inside `match/case` bodies causing `SyntaxError` (by @dbrattli)
* [Python] Fix exception variable captured in deferred closures causing `NameError` (PEP 3110 scoping) (by @dbrattli)
* [JS/TS] Support format specifiers and single hole in JSX string templates (by @MangelMaxime)
* [All] Fix generic parameter resolution in inline functions with static member constraints (by @Programmerino and @MangelMaxime)

## 5.0.0-rc.2 - 2026-03-03

### Added

* [Beam] Add arithmetic tests and support for DivRem, MinMagnitude, MaxMagnitude, Decimal rounding, BigInt.Log (by @dbrattli)
* [Beam] Add `fable_random.erl` and fix Random seeded/NextBytes tests (by @dbrattli)

### Fixed

* [Python] Fix `__hash__` to return native `int` instead of `int32` for Python 3.14 compatibility (by @dbrattli)
* [Beam] Fix optional arguments by unwrapping at call sites and padding missing trailing args (by @dbrattli)
* [Beam] Fix generic constraint interface dispatch (by @dbrattli)
* [Beam] Fix class constructor field invokes and explicit val fields (by @dbrattli)
* [Beam] Fix mutable record field mutation (by @dbrattli)

## 5.0.0-rc.1 - 2026-02-26

### Added

* [Beam] Add Erlang/BEAM compilation support: Fable2Beam transform, Beam Replacements, ErlangPrinter, and 31 runtime `.erl` modules. 2086 tests passing. (by @dbrattli)

### Fixed

* [Beam] Fix object expression self-references, constructor `as self` patterns, and property get/set key collisions in object expressions (by @dbrattli)
* [Python] Fix type var scoping for PEP 695 annotations: emit `Any` for type vars outside function scope and prevent non-repeated generic params from leaking into `ScopedTypeParams` (by @dbrattli)
* [JS/TS] Ignore extra args in FSharpType functions (by @olivercoad)

## 5.0.0-alpha.23 - 2026-02-13

### Fixed

* [Python] Fix HashSet operations (Count, Contains, Remove, UnionWith, IntersectWith, ExceptWith) to work with both native Python sets and custom MutableSet (by @dbrattli)
* [Python] Fix `Array.length`, `.Length`, `Array.isEmpty`, and `ResizeArray.Count` to use `len()` instead of `.length` property for plain Python list interop (by @dbrattli)
* [Python] Fix `Task<T>` pass-through returns not being awaited in if/else and try/with branches (by @dbrattli)
* [Python] Fix `:? T as x` type test pattern in closures causing `UnboundLocalError` due to `cast()` shadowing outer variable (by @dbrattli)

## 5.0.0-alpha.22 - 2026-02-03

### Changed

* [Python] Changed DU representation to use separate classes for each case (by @dbrattli)
* [Python] Fable will no longer auto-generate `__str__` or `__hash__` for custom types. Use the `Py.Stringable` and `Py.Hashable` marker interfaces to generate these methods (by @dbrattli)

### Added

* [Python] Added ABC base classes for F# types and Py marker interfaces for Python interop (by @dbrattli)
* [Python] Add tuple pattern matching with guards and improve match statement generation (by @dbrattli)
* [Python] Add Python 3.10+ match statement support for pattern matching (by @dbrattli)

### Fixed

* [Python] Fix curry/uncurry to handle arbitrary number of arguments (by @dbrattli)
* [Python] Fix type annotations for protocols, Option casting, and abstract classes (by @dbrattli)
* [Python] Fix type annotations for curried functions and numeric types (by @dbrattli)
* [Python] Fix type annotations for inref, IList, DateKind, and regex collections (by @dbrattli)
* [Python] Fix type annotations for protocols, ABCs, Atom, and Set module (by @dbrattli)
* [Python] Fix type annotations for async functions, date operations, and None handling (by @dbrattli)
* [Python] Fix type annotations for tuple indexing, generic defaults, and reflection (by @dbrattli)
* [All] Fix `StringBuilder.Chars` getter and setter (by @MangelMaxime)

## 5.0.0-alpha.21 - 2025-12-26

### Fixed

* [Python] Use Fable AST for type parameter extraction instead of Python AST heuristics (by @dbrattli)
* [Python] Fix library type stubs for parse_int32/64 and from_integer (by @dbrattli)
* [Python] Fix missing type parameters on generic methods (by @dbrattli)
* [JS/TS] Fix #4305 DateTimeOffset.Now returns wrong time (by @ncave)

## 5.0.0-alpha.20 - 2025-12-15

### Added

* [Python] Support catching Python `BaseException` subclasses (`KeyboardInterrupt`, `SystemExit`, `GeneratorExit`) for Python interop (by @dbrattli)

### Changed

* [Python] F# `task { }` expressions now generate Python `async def` functions (by @dbrattli)
* [Python] Generate idiomatic `except` clauses for typed exception patterns (by @dbrattli)

### Fixed

* [Python] Fix `ResizeArray` compatibility with `Seq`/`Array` functions (by @dbrattli)
* [Python] Fix `FSharpList` generic type parameter handling for `IEnumerable_1` compatibility (by @dbrattli)

## 5.0.0-alpha.19 - 2025-12-08

### Added

* [Python] Add `Array.skipWhile` support (by @dbrattli)
* [Python] Add `Array.takeWhile` support (by @dbrattli)
* [Python] Allow `IEnumerator_1` as base class to fix typing issues (by @dbrattli)
* [Python] Add Pythonic import path syntax for relative imports (`.module`, `..parent`, `...grandparent`) (by @dbrattli)
* [Python] Add `[<Py.DecorateTemplate>]` attribute for creating custom decorator attributes (by @dbrattli)
* [Python] Add `[<Py.ClassAttributesTemplate>]` attribute for creating custom class attribute shortcuts (by @dbrattli)
* [Python] Add `[<Py.DataClass>]` as a built-in shorthand for `[<Py.ClassAttributes(style = Attributes, init = false)>]` (by @dbrattli)

### Fixed

* [Python] Fix String.Concat spread operator issue in Python transpilation (by @dbrattli)
* [Python] Fix regression `[<Erase>]` on class types not preventing them from being emitted to Python (by @dbrattli)
* [Python] Fix regression `%A` format specifier to output booleans as lowercase `true`/`false` (by @dbrattli)
* [Python] Fix various bugs in fable-library numeric types and string operations (by @dbrattli)

### Changed

* [Python] `[<Py.Decorate>]` now emits decorator strings verbatim and adds `importFrom` parameter for explicit import control (by @dbrattli)

## 5.0.0-alpha.18 - 2025-12-04

### Fixed

* [Python] Fix `printf.cont()` not applying continuation function when currying (by @dbrattli)

### Added

* [Python] Add support for `[<Py.Decorate>]` attribute on methods (previously only worked on classes) (by @dbrattli)
* [Python] Add new `[<Py.ClassMethod>]` attribute to emit @classmethod instead of @staticmethod (by @dbrattli)
* [Python] Added support for Pydantic serialization of core numeric and array types (by @dbrattli)

## 5.0.0-alpha.17 - 2025-12-03

### Fixed

* [Python] Fix regression, record member method naming (by @dbrattli)
* [Python] Fix regression, named arguments not being converted to snake_case (by @dbrattli)
* [Python] Fix regression, erased interfaces should not generate code (#4277) (by @dbrattli)

### Changed

* [Rust] Update `fable-library-rust` dependencies (by @ncave)
* [All] Update TargetFramework to net10.0 (by @ncave)
* [All] Update FCS to latest (commit [cfda5f6](https://github.com/dotnet/fsharp/commits/cfda5f68f781f1b336b7d6c1689d69f2c34da751/)) (by @ncave)

## 5.0.0-alpha.16 - 2025-11-27

### Fixed

* [All] Fix quoted paths resolution by `Util.getExactFullPath` (by @MangelMaxime)

### Changed

* [All] Invoke MSBuild from Fable current working directory (by @cr3wdayt5p)
* [Python] fable-library for Python is now distributed via PyPI instead of being bundled in the NuGet package (by @dbrattli)

## 5.0.0-alpha.15 - 2025-11-19

### Added

* [TS] Added support for `erasableSyntaxOnly` in TypeScript (by @ncave)
* [All] Added some default `System` exception implementations (by @ncave)
* [All] Added `ofOption`/`toOption`/`ofValueOption`/`toValueOption` (by @ncave)
* [Python] Added `Decorate` attribute to add Python decorators to classes (by @dbrattli)
* [Python] Added `ClassAttributes` attribute to control Python class generation (@dbrattli)
* [Python] Added support for Python 3.14 (by @dbrattli)

### Changed

* [JS/TS] Replace the deprecated `substr` method with `slice` (by @Thorium)

### Fixed

* [TS] Fix ObjectExpr tests with multiple interfaces (by @ncave)
* [TS] Fix ObjectExpr abstract base constructor type (by @ncave)
* [JS/TS] Fix #4240 Missing DateTime constructor (by @ncave)
* [PHP] Fix php import extensions (by @MangelMaxime)
* [TS] Fix #3973 Typescript imports file extension (by @ncave)
* [TS] Fix support for abstract classes and members (by @ncave)
* [TS] Fix getters, setters, indexers in interfaces (by @ncave)
* [TS] Enable typedArrays flag usage for TypeScript (by @ncave)
* [All] Fix #4221 Fable.Type union case arg names (by @ncave)
* [All] Erase Nullable Reference Types to inner type (by @ncave)
* [Python] Improve Python (e.g. Pydantic) interop (by @dbrattli)
* [JS/TS] Fix comparers for non-nullable types (by @ncave)
* [Rust] Fix curried object expression getters (by @ncave)
* [Rust] Fix compiler-generated generic args (by @ncave)
* [All] Fixed #4041 missing unit argument (by @ncave)
* [JS/TS/Python] Fixed eq comparer mangling (by @ncave)
* [All] Fix all `BitConverter` return types (by @ncave)
* [TS] Don't cast union case types to `any` (by @ncave)
* [JS/TS] Fix Dictionary.ICollection.Remove (by @ncave)
* [TS/Dart] Fixed optional parameter types (by @ncave)
* [TS] Initialize un-initialized variables (by @ncave)
* [JS/TS] Replace `Error` with `Exception` (by @ncave)
* [All] Fix MSBuildResolver to include define when restoring the project (by @MangelMaxime)

## 5.0.0-alpha.14 - 2025-07-25

### Added

* [Python] Support for Nullable Reference Types (by @dbrattli)
* [JS/TS] Fix #3533: Add directives prologues supports (by @MangelMaxime)
* [JS/TS] Support for Nullable Reference Types (by @ncave and @MangelMaxime)
* [Rust] Initial support for Nullable Reference Types (by @ncave)

### Changed

* [Python] Use Python 3.12 type parameter syntax. Deprecate Python 3.10 and 3.11 (by @dbrattli)
* [Python] Records now snake-cases all member fields (by @dbrattli)
* [Python] Anonymous records now preserves the casing of member fields (by @dbrattli)
* [Python] Option type is now `Option[T]` instead of `T | None` (by @dbrattli)
* [Python] Use [uv](https://docs.astral.sh/uv/) instead of Poetry for package management (by @dbrattli)
* [Python] Fable Library for Python is now partially written in Rust (by @dbrattli)
* [All] Improve filewatcher error messages (by @goswinr)

### Fixed

* [Python] Fixed static properties and are now translated as Python class attributes (by @dbrattli)
* [Python] Fixed DateTime with DateTimeKind generates proper enum reference (#3689) (by @dbrattli)
* [Python] Fixed Dictionary KeyValuePair enumeration when casting to IEnumerable (#3771) (by @dbrattli)
* [Python] Fixed `createEmpty<T>` for interfaces using `SimpleNamespace` with type casting (#3604) (by @dbrattli)
* [Python] Fixed EmitMethod + ParamObject losing keyword arguments (#3871) (by @dbrattli)
* [Python] Fixed EmitConstructor + ParamObject losing keyword arguments (#3871) (by @dbrattli)
* [Python] Fixed DateTimeOffset.TryParse, ToString() and Offset property access (#3854) (by @dbrattli)
* [Python] Fixed anonymous records in Maps causing comparison errors (#3869) (by @dbrattli)
* [Python] Fixed handling of erased types for Python (#3968) (by @dbrattli)
* [Python] Fixed unit function (zero arguments functions) are transpiled inconsistently (#4126) (by @dbrattli)
* [Python] Fixed resource managers with empty body (#3912) (by @dbrattli)
* [Python] Fixed `Async.Sleep`to handle TimeSpan correctly (#4137) (by @dbrattli)
* [Python] Make sure snake-cased Record do not conflict (by @dbrattli)
* [Python] Do not return None | None for optional unit types (#4127) (by @dbrattli)
* [JS/TS] JSX : Alias `empty` CEs list to `null` when encountered in the `children` list (by @MangelMaxime)
* [JS/TS] JSX : Allow usage of `unbox` when definining properties for `JSX.create` (by @MangelMaxime)

## 5.0.0-alpha.13 - 2025-05-04

### Fixed

* [Python] Fixed testing with interfaces leads to incorrect pattern match (#3972) (by @dbrattli)
* [Python] Fixed error when type contains multiple generic type parameters (#3986) (by @dbrattli)
* [Python] Fixed import path handling for libraries (#4088) (by @dbrattli)
* [Python] Reenable type aliasing for imports with name "*" (by @freymauer)
* [JS/TS] Optimise JSX output in order to avoid F# list CEs to surface in it (by @MangelMaxime)

### Removed

* [All] Remove unused `Fable.Core` copy types from internal module (by @MangelMaxime)

## 5.0.0-alpha.12 - 2025-03-14

### Added

* [Python] Add support for `nullArgCheck`(by @MangelMaxime)
* [All] Add support for F# `nullness` (by @MangelMaxime)
* [JS/TS] Add support for `Unchecked.nonNull` (by @MangelMaxime)
* [All] Add support for `TreatWarningsAsErrors` (by @MangelMaxime)
* [JS] Don't generate an import statement for pojos defined in another file (by @shayanhabibi)

### Fixed

* [JS/TS] Make `nullArgCheck` report the same error message as on .NET (by @MangelMaxime)
* [TS] Sanitize DUs case names when generating constructor function (by @MangelMaxime)

## 5.0.0-alpha.11 - 2025-03-03

### Added

* [JS/TS] Add support for `CaseRules.LowerAll` on `StringEnums` (by @shayanhabibi)
* [Rust] Support Rust 2024 language edition (by @ncave)
* [JS/TS] Add `C` and `c` format for numeric types (by @MangelMaxime)
* [JS/TS] Add `B` and `b` format for numeric types (by @MangelMaxime)
* [JS/TS] Add `n` format for numeric types (by @MangelMaxime)
* [JS/TS] Generate compiler error when detecting an invalid/unsupported format specifier for numeric types (by @MangelMaxime)

### Fixed

* [JS/TS] Fix #4025: No reflection info for pojos (by @alfonsogarciacaro)
* [JS/TS] Fix #4049: decimal/bigint to integer conversion checks (by @ncave)
* [JS/TS] Fix `decimal` to `char` conversion checks (by @ManngelMaxime)
* [JS/TS] Propagate non-captured exception when running `Async.Start` or `Async.StartImmediate` (by @MangelMaxime)
* [JS/TS] Report an error at compilation time when trying to use `Async.RunSynchronously` (by @MangelMaxime)
* [JS/TS] Fix short `DateTime` and `DateTimeOffset` short format strings (by @MangelMaxime)
* [All] Don't scan system packages for plugins (by @MangelMaxime)
* [JS/TS] Fix date formatting when repeating a format token more than the known format (example repeating 'd' more than 4 times) (by @MangelMaxime)
* [Python] Fix date formatting when repeating a format token more than the known format (example repeating 'd' more than 4 times) (by @MangelMaxime)
* [JS/TS] Fix #4010: Supports direct nested types when using `jsOptions` (by @MangelMaxime)

    ```fs
    let opts =
        jsOptions<Level1> (fun o ->
            o.level2.level3.valueA <- 10
            o.level2.level3.valueB <- 20
            o.topValueA <- 20
        )
    ```

* [JS/TS] Fix numeric formats (by @MangelMaxime)

### Changed

* [JS/TS] Throw an error is an invalid Numeric format is provided (mimic .NET behavior) (by @MangelMaxime)

## 5.0.0-alpha.10 - 2025-02-16

### Added

* [Python] - Print root module and module function comments (by @alfonsogarciacaro)
* [Rust] Add support for module comments (by @ncave)
* [Rust] Add support for null strings (by @ncave)
* [TS/JS] `Pojo` attribute support (by @alfonsogarciacaro)

### Fixed

* [JS/TS] - Fix anonymous record printing (#4029) (by @alfonsogarciacaro)
* [Python] - Fix #3998: PhysicalEquality (by @alfonsogarciacaro)
* [Python] Resolve relative paths for non-qualified imports (#3481) (by @alfonsogarciacaro)
* [Python] `importSideEffects` shouldn't generate identifier (#3965) (by @alfonsogarciacaro)
* [JS/TS] Fix #4031: Hoist vars locally in for and while loops (@alfonsogarciacaro)

### Changed

* [JS/TS] In `JSX`, generate self closing element when element has no children (#4037) (by @shayanhabibi)

## 5.0.0-alpha.9 - 2025-01-28

### Fixed

* [All] Add `--realsig+` to fix `Method not found: 'Boolean Fable.CompilerOptions.Equals` (by @nojaf)

## 5.0.0-alpha.8 - 2025-01-27

### Added

* [TS] Include XML Doc comment on interface properties (by @Freymaurer)
* [TS] Generate `interface` type when using the "ParamObject" class pattern (by @MangelMaxime)
* [Rust] - Initial support for null values (by @ncave)

## 5.0.0-alpha.7 - 2025-01-23

### Fixed

* [All] Disable .NET Welcome message when cracking project (#4014) (by @MangelMaxime)

## 5.0.0-alpha.6 - 2025-01-23

### Added

* [All] Add `StringBuiler.Append(c: char, repeatCount: int)` overload (by @roboz0r)
* [All] Added primitive types equality and comparison (by @ncave)
* [All] Updated FCS to latest F# 9.0 (by @ncave)
* [All] Updated Fable-FCS to latest F# 9.0 (by @ncave)
* [All] Updated metadata to latest .NET 9.0 (by @ncave)
* [All] Updated FCS type constraints (by @ncave)

### Fixed

* [Python] Add missing unicode categories in python library (by @joprice)
* [All] Log JSON output if we fail to parse MSBuild result (by @MangelMaxime)

## 5.0.0-alpha.5 - 2025-01-09

### Added

* [JS/TS/Python] Add new `TimeSpan` overloads support coming from .NET 9.0 (by @MangelMaxime)
* [Rust] Add new `TimeSpan` overloads support coming from .NET 9.0 (by @ncave)

### Fixed

* [JS/TS] Fix `DateTimeOffset.ToLocalTime` (by @MangelMaxime)

## 5.0.0-alpha.4 - 2025-01-03

### Fixed

* [TS] Make discriminated union `.Is*` properties works (@MangelMaxime)
* [JS/TS/Python] Fix `h` in `DateTime.ToString` (@MangelMaxime)
* [JS/TS] Fix `hh` in `DateTime.ToString` (@MangelMaxime)
* [JS/TS] Don't generate the setter code if a property is decorated with `[<Erase>]` (@MangelMaxime)

## 5.0.0-alpha.3 - 2024-12-18

### Fixed

* [Python] Fix type testing against `uint8`, `uint32`, `uint64`, `decimal` (@MangelMaxime)
* [JS/TS] Workaround source map generation bug (deteriorate them a little) (@MangelMaxime)

## 5.0.0-alpha.2 - 2024-11-25

### Fixed

* [All] Allow Fable 5 to be used with Fable 4 plugins (@ncave)

## 5.0.0-alpha.1 - 2024-11-24

### Added

* [All] Add `--legacyCracker` as a fallback (@MangelMaxime)

### Changed

* [All] Make MSBuildCracker the default (@MangelMaxime)
* [All] Replace `FABLE_COMPILER_4` with `FABLE_COMPILER_5` as the compiler directive (@MangelMaxime)
* [All] Move TargetFramework to `net8.0` (@ncave)

## 4.0.0-alpha-016 - 2024-11-19

### Changed

* Fable 4.24.0

## 4.0.0-alpha-015 - 2024-10-28

### Changed

* Fable 4.23.0

## 4.0.0-alpha-014 - 2024-10-02

### Changed

* Fable 4.22.0

## 4.0.0-alpha-013 - 2024-09-19

### Changed

* [All] Don't hide original error when failing to scan an assembly for plugin (#3896) (by @MangelMaxime)

## 4.0.0-alpha-012 - 2024-06-17

### Fixed

* [JS/TS] Fixed unwrapping optional arguments (#3847) (by @ncave)

## 4.0.0-alpha-011 - 2024-06-13

### Changed

* Fable 4.19.1

## 4.0.0-alpha-010 - 2024-05-24

### Fixed

* [GH-3835](https://github.com/fable-compiler/Fable/pull/3835) [All] Use case insensitive comparison when searching for dependencies between fable packages (by @ThisFunctionalTom)

## 4.0.0-alpha-009 - 2024-05-24

### Changed

* Fable 4.18.0

## 4.0.0-alpha-008 - 2024-02-27

### Fixed

* [GH-3769](https://github.com/fable-compiler/Fable/pull/3769) The dependent files of the current file should be detected for the signature file if there is one present. (by @nojaf)
* [GH-3769](https://github.com/fable-compiler/Fable/pull/3769) Local plugin build does not run indefinably. (by @nojaf)

## 4.0.0-alpha-007 - 2024-02-20

### Added

* [GH-3758](https://github.com/fable-compiler/Fable/pull/3758) Endpoint to get Fable.AST for a file. (by @nojaf)

### Fixed

* [GH-3763](https://github.com/fable-compiler/Fable/pull/3763) Redirect plugin build stdout and pass to logger. (by @nojaf)

## 4.0.0-alpha-006 - 2024-02-12

### Changed

* Update to Fable.AST 4.4.0

## 4.0.0-alpha-005 - 2024-02-12

### Changed

* [GH-3742](https://github.com/fable-compiler/Fable/pull/3742) Return diagnostics in compile response (by @nojaf)
* [GH-3746](https://github.com/fable-compiler/Fable/pull/3746) Extract type-checking from compilation (by @nojaf)

## 4.0.0-alpha-004 - 2024-01-30

### Changed

* [GH-3724](https://github.com/fable-compiler/Fable/pull/3724) Internalize `GetFableModulesFromDir` &amp; `GetFableModulesFromProject` (by @nojaf)

## 4.0.0-alpha-003 - 2024-01-30

* [GH-3720](https://github.com/fable-compiler/Fable/pull/3720) Introduce `ProjectCrackerResolver` allowing customizing the project resolution (by @nojaf)

## 4.0.0-alpha-002 - 2024-01-25

### Changed

* Respect file extension from `CliArgs`
* Use `Microsoft.Extensions.Logging`
* Load Fable plugins

## 4.0.0-alpha-001 - 2023-12-14

* Initial release

## 4.0.0-beta-001 - 2023-12-14 [YANKED]

* Initial release
