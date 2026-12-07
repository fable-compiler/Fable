# Worker harness

Drives `dist/worker.min.js` from Node, over the same Thoth-encoded protocol it speaks in a browser
(`src/Messages.fs`). The worker only needs four browser globals - `self`, `importScripts`,
`postMessage` and `fetch` - so a `vm` context is enough to run the real published artifact outside a
browser, which is otherwise the only place it can be exercised.

It runs as part of `./build.sh test standalone`, which is what CI calls. To iterate on it directly:

```bash
./build.sh standalone                 # or worker-js, to rebuild just the worker
node src/fable-standalone/test/worker/run.mjs
```

Options:

| Option | Meaning |
| --- | --- |
| `--files 12` | how many files to compile (default 6) |
| `--dist <path>` | a different build, e.g. an unpacked npm tarball |
| `--metadata <path>` | assemblies directory (defaults to `src/fable-metadata/lib`) |
| `--precompiled <path>` | output directory of `fable precompile`, referenced as a precompiled library |
| `--answer-limit 120000` | how many milliseconds to wait for an answer (default 120000) |

The fixture is generated, so nothing is downloaded.

## What it checks

It hovers a library function and a documented user function, and checks that the tooltip signature
has no stray spaces and keeps the FCS tags and the XML doc. It then asks for the declaration of a
project symbol, an FSharp.Core symbol and a .NET symbol, and checks that the three stay apart.
Finally it asks for every use of a project symbol and checks that the definition is marked.
It also lists completions and fetches the description of one of them by name. It checks that no two
completions have the same name and that an unknown name gives no tooltip. It fetches the description
of a completion that needs backticks by its `NameInList`.
The parsed fixture carries one warning and one error, checked for their FCS code and severity.
Finally it tokenizes a snippet with a multi-line string and an inactive `#if` block, and asks for the
semantic classification of the parsed fixture.

With `--precompiled`, it gives the URLs of the inline expressions to the worker, and checks that the
worker fetches them. It compiles a call to an inline member and a call to a member that is not
inline of the precompiled library. It checks that the inline member imports from `fable-library-js`
and that the other member is imported from the output file of the precompiled library.
It repeats this for different user file names, and through the manager with its own
`IPrecompiledInfo` and `IWriter`.
It loads the library with no `InlineExprChunkUrls`, and checks that a call to an inline member gives
an error and that a call to another member compiles. It puts each inline expression in its own file,
answers them in the reverse order, and checks that calls to two inline members compile.

It sends `CreateChecker` requests that cannot load: a precompiled library of a different Fable
version, an assembly that gives an HTTP error, a network error or a response that is not an assembly,
a file of inline expressions that gives an HTTP error or a network error,
a file of inline expressions that is an HTML page, a file that is not complete or JSON that is not
an array,
a number of `InlineExprChunkUrls` that is different from the number of `InlineExprHeaders`,
assemblies that the F# compiler cannot import (a file that is not complete, another assembly at the
`Url` of `FSharp.Core`, a `Name` with `.dll`, a `-r:` option),
and a language that is not supported. It checks that each `LoadFailed` message names the cause and
that the console has the error. It checks that the assembly URL has `RefsExtraSuffix`, and that it
has one slash after a `RefsDirUrl` that ends with slashes. It checks that the console has the error
of a `CompilerCrashed` answer.
It sends a `CreateChecker` request with a missing field during a load that fails, during a load that
succeeds and after `Loaded`. It checks that each one gets `InvalidRequest`.
It sends `CreateChecker` after `Loaded`, with other assemblies, with and without the precompiled
library, and with a load that fails. It checks that a successful load replaces the assemblies, the
parse results and the completions, and that a load that fails changes nothing. It sends `ParseCode`
and `CompileCode` before the answer of `CreateChecker`, and checks that they use the new state after
`Loaded` and the previous state after `LoadFailed`.
It sends the loads that the F# compiler cannot import, and a `ChangeOptions` with a `-r:` option,
after `Loaded`. It checks that the worker keeps the previous state.
It measures the heap after `CreateChecker` requests that follow `Loaded`, and fails if the heap
increases by more than 60 MB: the worker must not keep the state that a request replaced.
It does the same measurement for `ChangeOptions` requests that each have parse, compile and tooltip
requests after them.
It also sends `ChangeOptions` requests that each have only one `CompileCode` request after them, and
fails if the heap increases by more than 30 MB.
It loads assemblies from `ExtraRefs` with and without a `Url`, and compares the URLs that the worker
fetches. It gives a `Url` to a core assembly, and checks that the worker fetches it one time, from
that URL. It checks that a `Url` that fails is in the `LoadFailed` message.
It compiles with `FableLibraryUrl` absent, `null`, with a final slash and without one, and compares
the imports in JavaScript and TypeScript. It checks that the Python, Erlang, Dart and Rust outputs do
not change, and that an inline member of the precompiled library imports from the URL.
It compiles an array of integers with `TypedArrays` absent, `null`, `true` and `false`, in
`CreateChecker` and in `ChangeOptions`. It checks that only `false` gives a plain array, and that a
change of `TypedArrays` keeps the checker.

It gives an `Id` to each request, and checks that the next answer is the expected one and has that
`Id`. A missing answer stops the run after the time of `--answer-limit`.
It sends requests that the worker cannot decode, and checks that each one gets one `InvalidRequest`
with the `Id` when it is readable, and that the answer and the console have the name of the incorrect
field. It sends a burst of correct, failing and incorrect requests, and compares the list of answers.
It sends the requests that have an optional `File` with the field, without the field and with `null`,
and checks that the answer is for the correct file. It sends them for a file that is not parsed, and
checks that each one gets `FileNotParsed` with the name of the file.
It sends the same requests after `CompileCode`, without a parse request, and checks that they answer
for the compiled source, also if the compilation has an error.
It checks that a file of `CompileFiles` gets `FileNotParsed`, and that `CompileFiles` keeps the
results of `ParseFile`. It compiles a project, checks it with an added file, sends a tooltip request
for a file of the first compile, and checks that the next `ParseFile` and `CompileFiles` give no
error.
It sends them after a `ChangeOptions` request, and checks that they answer from the results of the
previous options.
It starts a second worker, sends requests before `CreateChecker` has an answer, and checks that each
one gets its answer after `Loaded`. It then sends `CompileFiles` and `Tokenize` without their optional
fields.

It creates checkers with a reference for which `readAllBytes` returns no bytes or bytes that are not
an assembly, and checks that each error
names the assembly.

With `--precompiled`, it counts the `JSON.parse` calls for a chunk of inline expressions. It checks
that the compilations in the worker and in the manager parse a chunk once for different files and
languages. It checks
that a new `IPrecompiledInfo` object, and a chunk text that changes in the same object, give new
code. It checks that a chunk that the host cannot give or that has an incorrect shape gives an
error and is not kept.

Beyond "the compile finished and returned a module per file", it measures the **stack headroom the
compiler is handed for each file** and fails if it drifts between files.

That is not an abstract worry. A browser worker gets a smaller stack than Node does - roughly what
`node --stack-size=700` gives - and Fable's JS `Async` runs each bind's continuation inside the
caller's frame, unwinding only every 2000 of them (`Trampoline.maxTrampolineCallCount`). Printing a
file binds once per top-level declaration, so before this was fixed each file was handed whatever
the previous file's printing had left:

```text
headroom fell from 12501 to 6165 frames across 6 files (12501, 10389, 8277, 6165, 11151, 9039)
```

Half the stack gone, and then the deeply recursive `CompileToTargetAst` runs on what remains. In
Node that only showed up under `--stack-size=400`; in a browser worker it was a
`CompilerCrashed: Maximum call stack size exceeded` that no one could reproduce off-browser.

It measures the same headroom for each of 200 requests that wait in the queue of the worker, and
fails if it drifts between requests. `MailboxProcessor.Receive` continues in the caller's frame when
a message is in the queue, so before this was fixed each request ran on the stack of the requests
before it:

```text
200 queued requests: stack headroom 12554 frames, worst request kept 65%
```

In a Chromium worker, about 145 requests in the queue stopped the worker: it gave no more answers.

To see the margin directly, give Node a smaller stack than a browser worker has:

```bash
node --stack-size=300 src/fable-standalone/test/worker/run.mjs
```
