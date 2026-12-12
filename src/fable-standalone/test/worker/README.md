# Worker tests

These tests drive `dist/worker.min.js` from Node, over the same Thoth-encoded protocol that a browser
uses (`src/Messages.fs`). The worker runs in a `vm` context that has the four browser globals it needs:
`self`, `importScripts`, `postMessage` and `fetch`. The fixtures are generated, so nothing is downloaded.

`./build.sh test standalone` runs them with a precompiled library. CI uses this command.

## Build

The tests use the files in `dist`. Build them again after a change:

| Change in | Command | Output |
| --- | --- | --- |
| `src/Worker` | `./build.sh worker-js` | `dist/worker.min.js` |
| The compiler or `src/Main.fs` | `./build.sh standalone` | `dist/bundle.min.js` and `dist/worker.min.js` |

The compiler is in `bundle.min.js`. `./build.sh worker-js` does not change it.

## Run

Go to `src/fable-standalone`:

```bash
cd src/fable-standalone
```

Run all the tests:

```bash
npm test
```

`npm test` runs `node --test test/worker/*.test.mjs`.

Run one area:

```bash
node --test --test-name-pattern="^load" test/worker/*.test.mjs
node --test test/worker/editor.test.mjs
```

A test can use the state that the tests before it in the same `describe` made. Select a `describe`, not
one test in it.

`./build.sh test standalone` adds `--test-timeout 600000`.

## Precompiled library

`precompiled.test.mjs` needs the output of `fable precompile`. Make it from the root of the repository:

```bash
dotnet run -c Release --project src/Fable.Cli -- precompile tests/Integration/Integration/precompiledInline/library/library.fsproj --outDir temp/tests/StandalonePrecompiled --noCache
```

`./build.sh test standalone` writes the same directory.

The tests use `FABLE_WORKER_PRECOMPILED`. If it is not set, they use `temp/tests/StandalonePrecompiled` when this directory exists. If neither is available, the tests of `precompiled.test.mjs` are skipped.

The directory must contain `fable_modules/precompiled_info.json`. If it does not, the tests stop with an error.

## Files

| File | Area |
| --- | --- |
| `helpers.mjs` | The worker in a `vm` context, the fake `fetch`, `ask`, `compile` and the fixtures |
| `load.test.mjs` | `CreateChecker`: `Loaded`, `LoadFailed`, `ExtraRefs`, a load after `Loaded` |
| `compile.test.mjs` | `CompileFiles`, `FilesToEmit`, the stack headroom and `CompileCode` after `ParseCode` |
| `editor.test.mjs` | Tooltips, declarations, symbol uses, completions, tokens and classification |
| `options.test.mjs` | `ChangeOptions`, defines, `FableLibraryUrl` and `TypedArrays` |
| `languages.test.mjs` | Python imports and BEAM names |
| `precompiled.test.mjs` | A precompiled library, and the `JSON.parse` calls for a chunk of inline expressions |
| `manager.test.mjs` | The manager API, without the worker, and the reuse of the last check by `ParseAndCheckFileInProject` |
| `protocol.test.mjs` | Requests that cannot be decoded, the order of the answers and their `Id`, `DropOlder` |
| `memory.test.mjs` | The heap after requests that replace the state |

`post` calls the message listener of the worker synchronously. In `protocol.test.mjs`, only the `DropOlder` test that posts from `setTimeout` checks that the worker yields before it starts a `ParseCode` or `CompileCode`.

## Answers

| Function | Returns |
| --- | --- |
| `ask(request, fields, expected)` | The fields of the answer, as the worker sends them, for example `Id`, `Code` and `Diagnostics` for `FilesCompiled` |
| `load`, `changeOptions`, `compileFiles` | The same as `ask` |
| `compile(code, language)` | `{ code, diagnostics, language, checker }`. `checker` is `Stats.FCS_checker` of `CodeCompiled` |
| `burst(send, count)` | The answers as `Kind#Id`, with the extra answers at the end |

`ask` fails if the answer has another kind or another `Id`, or if no answer comes in `FABLE_WORKER_ANSWER_LIMIT` milliseconds.
After this failure, each request to the same worker fails with `worker out of sync since "<request>"`.

`burst` waits 1000 ms after the last expected answer, and `extraAnswers(waitMs)` waits `waitMs`. Each answer that comes in this time is an extra answer.

## Settings

| Environment variable | Value |
| --- | --- |
| `FABLE_WORKER_DIST` | Directory of `worker.min.js`, for example an unpacked npm tarball. Default: `dist` |
| `FABLE_WORKER_METADATA` | Directory of the assemblies. Default: `src/fable-metadata/lib` |
| `FABLE_WORKER_PRECOMPILED` | The `--outDir` of `fable precompile`, referenced as a precompiled library. Default: `temp/tests/StandalonePrecompiled` if it exists |
| `FABLE_WORKER_FILES` | Number of files that `compile.test.mjs` compiles. Default: `6` |
| `FABLE_WORKER_ANSWER_LIMIT` | Milliseconds to wait for an answer. Default: `120000` |

## Stack headroom

`compile.test.mjs` counts the free stack frames when the compiler starts each file, and when the worker
starts each of 200 requests in its queue. The test fails if a file gets less than 95% of the frames of the
first file, or a request less than 95% of the frames of the best request. A failure means that a file or a request runs on the stack that the one before it used. The
known causes are the continuations of Fable's JS `Async` (`Trampoline.maxTrampolineCallCount`) and
`MailboxProcessor.Receive` with a message in the queue.

A browser worker has approximately 700 KB of stack. CI uses the default stack size of Node.
`--stack-size=300` gives a smaller stack, and makes the headroom tests stricter:

```bash
node --stack-size=300 --test test/worker/compile.test.mjs
```
