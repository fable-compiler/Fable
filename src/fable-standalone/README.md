# fable-standalone

The Fable compiler, compiled to JavaScript. It compiles F# code in environments that have JavaScript but not .NET (browser, Node.js). The output is the source code of the target language.

## Package content

| Path | Content |
| --- | --- |
| `dist/bundle.min.js` | The compiler. It sets the global `__FABLE_STANDALONE__`. |
| `dist/worker.min.js` | A web worker for the compiler. It loads `bundle.min.js` from its own directory. |
| `dist/fable-library-js/` | The JavaScript runtime library that the compiled code imports. |
| `src/Messages.fs` | The F# types of the worker messages and of their content. It depends on `Fable.Core` only. |
| `src/Interfaces.fs` | The F# types of the compiler API. It uses the types of `src/Messages.fs`. |
| `src/Worker/Shared.fs` | The `Thoth.Json` decoders of the worker messages, and `ObservableWorker`. |

The package does not contain the .NET assemblies that the compiler reads. They are in `@fable-org/fable-metadata`.

## `fableVersion`

`package.json` has the version of Fable that the bundle was built from:

```json
{
    "version": "3.0.0",
    "fableVersion": "5.14.0"
}
```

`manager.Version` and the `Loaded` answer of the worker give the same version at run time.

## Compiler API

`__FABLE_STANDALONE__.init()` returns an `IFableManager`.

```fsharp
open Fable.Core
open Fable.Standalone

type IFableInit =
    abstract init: unit -> IFableManager

[<Global("__FABLE_STANDALONE__")>]
let FableInit: IFableInit = jsNative

type Writer() =
    let sb = System.Text.StringBuilder()

    interface IWriter with
        member _.Write(str) =
            async { sb.Append(str) |> ignore }

        member _.MakeImportPath(path) = path
        member _.AddSourceMapping(_) = ()
        member _.Dispose() = ()

    member _.Result = sb.ToString()

let compile (references: string[]) (readAllBytes: string -> byte[]) (source: string) =
    async {
        let manager = FableInit.init ()
        let checker = manager.CreateChecker(references, readAllBytes, [||], "javascript")

        let results =
            manager.ParseAndCheckProject(checker, "project.fsproj", [| "Program.fs" |], [| source |])

        let result =
            manager.CompileToTargetAst("fable-library-js", results, "Program.fs", None, "javascript")

        let writer = new Writer()
        do! manager.PrintTargetAst(result, writer)
        return writer.Result, Array.append results.Errors result.FableErrors
    }
```

- `references` has the assembly names without `.dll`.
- `readAllBytes` gets an assembly name with `.dll` and returns the bytes of the assembly.
- The first argument of `CompileToTargetAst` is the directory that the output uses for the imports of the runtime library.
- The last argument of `CreateChecker` and of `CompileToTargetAst` is the target language. The two must be the same. Refer to [Languages](#languages).

## Languages

| Language | Names |
| --- | --- |
| JavaScript | `javascript`, `js` |
| TypeScript | `typescript`, `ts` |
| Python | `python`, `py` |
| Dart | `dart` |
| Rust | `rust`, `rs` |
| Erlang | `beam`, `erlang` |

The names are not case-sensitive.

## Worker

`worker.min.js` is a classic worker. Do not start it as a module worker.

```js
const worker = new Worker("https://example.com/fable-standalone/dist/worker.min.js")
```

The worker receives and sends strings. Each string is the JSON of an array with two items: the name of the message and an object with the fields.

```js
worker.postMessage(JSON.stringify(["CreateChecker", { Id: 1, RefsDirUrl: "https://example.com/metadata", Language: "javascript", OtherFSharpOptions: [] }]))
worker.postMessage(JSON.stringify(["CompileFiles", { Id: 2, Files: [{ Name: "Program.fs", Content: "module Program" }] }]))

worker.addEventListener("message", (event) => {
    const [name, fields] = JSON.parse(event.data)
    if (name === "FilesCompiled" && fields.Id === 2) console.log(fields.Code[0])
})
```

- Each request has an `Id`, which is an integer. The client selects the value.
- Each request gets one answer. The answer has the `Id` of the request.
- The answers come in the order of the requests.
- An optional field can be absent or `null` in a request. In an answer, a field that has no value is absent.
- The worker ignores the keys that it does not know.
- `Line` is 1-based and `Column` is 0-based. `LineText` is the full text of the line.
- `Language` is one of the names in [Languages](#languages).
- A file is an object with `Name` and `Content`.

The F# types are `WorkerRequest` and `WorkerAnswer` in `src/Messages.fs`. Refer to [F# client](#f-client).

### Requests

All the requests have the required field `Id`.

| Request | Other required fields | Optional fields | Answer |
| --- | --- | --- | --- |
| `CreateChecker` | `RefsDirUrl`, `Language`, `OtherFSharpOptions` | `ExtraRefs`, `RefsExtraSuffix`, `PrecompiledInfo`, `FableLibraryUrl`, `TypedArrays` | `Loaded` or `LoadFailed` |
| `ChangeOptions` | `Language`, `OtherFSharpOptions` | `TypedArrays` | `OptionsChanged` |
| `ParseCode` | `Code` | `File`, `Classify`, `DropOlder` | `ParsedCode` or `Cancelled` |
| `ParseFile` | `File`, `Files` | | `ParsedCode` |
| `CompileCode` | `Code` | `File`, `Classify`, `DropOlder` | `CodeCompiled` or `Cancelled` |
| `CompileFiles` | `Files` | `FilesToEmit` | `FilesCompiled` |
| `Tokenize` | `Source` | `Defines` | `Tokenized` |
| `GetSemanticClassification` | | `File` | `FoundSemanticClassification` or `FileNotParsed` |
| `GetTooltip` | `Line`, `Column`, `LineText` | `File` | `FoundTooltip` or `FileNotParsed` |
| `GetCompletions` | `Line`, `Column`, `LineText` | `File` | `FoundCompletions` or `FileNotParsed` |
| `GetCompletionDescription` | `Name` | | `FoundCompletionDescription` |
| `GetDeclarationLocation` | `Line`, `Column`, `LineText` | `File` | `FoundDeclarationLocation` or `FileNotParsed` |
| `GetSymbolUses` | `Line`, `Column`, `LineText` | `File` | `FoundSymbolUses` or `FileNotParsed` |

A request can also get one of these answers:

| Answer | Condition |
| --- | --- |
| `InvalidRequest` | The worker cannot decode the request, or the compiler is not loaded. |
| `CompilerCrashed` | The compiler is loaded and the request fails. |

The worker also writes an error to the console for a request that it cannot decode, for `LoadFailed` and for `CompilerCrashed`.

| Field | Type | Content |
| --- | --- | --- |
| `Id` | integer | The identifier of the request. |
| `RefsDirUrl` | string | The URL of the directory that has the assemblies. The assemblies are in the `lib` directory of `@fable-org/fable-metadata`. |
| `ExtraRefs` | object[] | The assemblies to load in addition to those of `Fable.Metadata.coreAssemblies`. Refer to [`ExtraRefs`](#extrarefs). Default: none. |
| `RefsExtraSuffix` | string | A suffix for the assembly URLs that the worker makes from `RefsDirUrl`. The worker fetches `<RefsDirUrl>/<name>.dll<RefsExtraSuffix>`. Default: no suffix. |
| `OtherFSharpOptions` | string[] | Options for the F# compiler. An empty array means no options. Fable options such as `--typedArrays` have no effect here. |
| `TypedArrays` | boolean | `true`: the output uses JavaScript typed arrays for the numeric arrays. `false`: it uses `Array`. Default: `true`. |
| `PrecompiledInfo` | object | The data of a precompiled library. Default: no precompiled library. |
| `FableLibraryUrl` | string | The base of the imports of the runtime library, for JavaScript and TypeScript. Refer to [`FableLibraryUrl`](#fablelibraryurl). Default: `fable-library-js` or `fable-library-ts`. |
| `Code` | string | The F# source of one file. |
| `Files` | file[] | The files of the project, in the order of compilation. |
| `File` of `ParseFile` | string | The `Name` of the file to check. |
| `File` of `ParseCode` and `CompileCode` | string | The name of the file of `Code`. It must end with `.fs` or `.fsx`, and use `/` as the separator. The diagnostics, the ranges and the results use this name. Default: `test.fs`. An empty string also means `test.fs`. |
| `File` of the other requests | string | The `File` of a `ParseFile`, `ParseCode` or `CompileCode` request. Default: the file of the last `ParseCode` or `CompileCode` request, or `test.fs`. An empty string also means the default. |
| `Classify` | boolean | `true`: the answer has the `Classification` of the file. Default: `false`. |
| `DropOlder` | boolean | `true`: the worker drops the older requests of the same kind and for the same `File` that are in its queue. Refer to [`DropOlder`](#dropolder). Default: `false`. |
| `FilesToEmit` | string[] | The `Name` of each file to compile. The worker checks all the files. Default: all the files. An empty array also means all the files. |
| `Source` | string | The F# source to tokenize. |
| `Defines` | string[] | The symbols that are defined for `#if`. Default: none. |
| `Name` | string | The `NameInList` of an item in the `Items` of the last `FoundCompletions` answer. |

### Answers

All the answers have the field `Id`.

| Answer | Other fields |
| --- | --- |
| `Loaded` | `Version` |
| `LoadFailed` | `Message` |
| `OptionsChanged` | |
| `InvalidRequest` | `Message` |
| `ParsedCode` | `Diagnostics`, `Classification` |
| `CodeCompiled` | `Code`, `Language`, `Diagnostics`, `Stats`, `Classification` |
| `FilesCompiled` | `Code`, `Language`, `Diagnostics`, `Stats` |
| `CompilerCrashed` | `Message` |
| `Tokenized` | `Lines` |
| `FileNotParsed` | `File` |
| `FoundSemanticClassification` | `Items` |
| `FoundTooltip` | `Tooltips` |
| `FoundCompletions` | `Items` |
| `FoundCompletionDescription` | `Tooltips` |
| `FoundDeclarationLocation` | `Location` |
| `FoundSymbolUses` | `Uses` |
| `Cancelled` | |

The types of `Fable.Standalone` that the answers use are in `src/Messages.fs`. A type that has `[<StringEnum>]` is a string in the JSON: the name of the case with a lowercase first letter, for example `"error"` or `"inactiveCode"`. A field with the value `None` is absent.

| Field | Type | Content |
| --- | --- | --- |
| `Id` | integer | The `Id` of the request. In `InvalidRequest`, it is absent if the worker cannot read the `Id` of the request. |
| `Version` | string | The version of Fable. |
| `Message` | string | The error message. |
| `Diagnostics` | `Fable.Standalone.Error[]` | The errors and the warnings. |
| `Code` of `CodeCompiled` | string | The output. It is empty if there is an F# error. |
| `Code` of `FilesCompiled` | string[] | The output of each file of `FilesToEmit`, in the same order. It is an empty array if there is an F# error. |
| `Language` | string | The `Language` of the last `CreateChecker` or `ChangeOptions` request. |
| `Stats` | object | The durations in milliseconds: `FCS_checker`, `FCS_parsing`, `Fable_transform`. `FCS_checker` is the time to make the checker and import the assemblies. |
| `Lines` | `Fable.Standalone.Token[][]` | The tokens of each line of `Source`. |
| `File` | string | The name of the file that is not parsed. If the request has no `File` or an empty `File`, it is the file of the last `ParseCode` or `CompileCode` request, or `test.fs`. |
| `Classification` | `Fable.Standalone.SemanticClassification[]` | The same as the `Items` of `FoundSemanticClassification` for the file, if the request has `Classify` set to `true`. Otherwise, an empty array. It is always empty for `ParseFile`. |
| `Items` of `FoundSemanticClassification` | `Fable.Standalone.SemanticClassification[]` | The classified ranges of the file. |
| `Items` of `FoundCompletions` | `Fable.Standalone.Completion[]` | The completions. |
| `Tooltips` | `Fable.Standalone.ToolTip[]` | The tooltips. |
| `Location` | `Fable.Standalone.DeclarationLocation` | A union case: an array of the case name and the fields. |
| `Uses` | `Fable.Standalone.SymbolUse[]` | The uses of the symbol in the file. |

A compilation is successful if no item of `Diagnostics` has the `Severity` `"error"`. If the error is from Fable, the `Code` of the item is `"FABLE"`, or `"EXCEPTION"` for an exception in the compiler, and the `Code` of the answer can have output.

The worker answers `FileNotParsed` if no `ParseCode`, `ParseFile` or `CompileCode` request checked the file. The `Items` of the last `FoundCompletions` answer do not change.

`CompileCode` replaces the results of its file, as `ParseCode` does, also if the compilation has errors. The results of the other files do not change. `CompileFiles` does not change the results. To send requests that have `File` for a file of a project, send `ParseFile` first.

`ChangeOptions` keeps the results. They are from the options of the request that checked the file.

`FoundCompletionDescription` has an empty `Tooltips` if no item has the `Name`. If two items have the same `NameInList`, the worker uses the first.

### `CreateChecker`

`CreateChecker` must be the first request. The worker keeps the requests that it receives during the load, and answers them after `Loaded` or `LoadFailed`.

`CreateChecker` can be sent again after `Loaded`, to use other assemblies or another precompiled library in the same worker.

| Answer | State of the worker |
| --- | --- |
| `Loaded` | The worker uses the assemblies, the precompiled library, the language and the options of the new request. It discards the results of `ParseCode`, `ParseFile` and `CompileCode`, and the completions. The default `File` of the other requests is `test.fs` again. |
| `LoadFailed` | The worker keeps the assemblies, the precompiled library, the language, the options, the parse results and the completions that it had before the request. |

A request that comes during the load uses the new state after `Loaded`, and the previous state after `LoadFailed`.

```json
["Loaded", { "Id": 1, "Version": "5.14.0" }]
```

```json
["LoadFailed", { "Id": 1, "Message": "Cannot load FSharp.Core.dll from https://example.com/metadata/FSharp.Core.dll: 404 Not Found" }]
```

The worker answers `LoadFailed` in these conditions:

- It cannot fetch an assembly. The message has the assembly name, the URL and the HTTP status or the network error.
- A response is not an assembly. The message has the assembly name and the URL.
- The F# compiler cannot import the assemblies. The message starts with `Cannot import the assemblies`. Examples: a file that is not complete, a `Name` that ends with `.dll`, a `-r:` option in `OtherFSharpOptions` for an assembly that is not loaded.
- `PrecompiledInfo` is from a different Fable version. The message has the two versions.
- It cannot fetch an item of `InlineExprChunkUrls`. The message has the URL and the HTTP status or the network error.
- A response for an item of `InlineExprChunkUrls` is not a JSON array. Examples: an HTML page, a file that is not complete. The message has the URL and the cause.
- `InlineExprChunkUrls` is not empty and does not have one URL for each item of `InlineExprHeaders`.
- The language is not supported.

After a `LoadFailed` answer to the first `CreateChecker`, the compiler is not loaded. Send `CreateChecker` again.

### `DropOlder`

A `ParseCode` request with `DropOlder` set to `true` drops the older `ParseCode` requests for the same `File` that are in the queue of the worker. A `CompileCode` request with `DropOlder` set to `true` drops the older `CompileCode` requests for the same `File` in the same way. A request without `File` or with an empty `File` is for `test.fs`. The worker answers `Cancelled` to each dropped request, in the order of the requests.

```js
worker.postMessage(JSON.stringify(["ParseCode", { Id: 5, Code: "module Test\nlet a = 1" }]))
worker.postMessage(JSON.stringify(["ParseCode", { Id: 6, Code: "module Test\nlet a = 12", DropOlder: true }]))
```

If the worker did not start request 5, the answers are:

```text
["Cancelled", { "Id": 5 }]
["ParsedCode", { "Id": 6, "Diagnostics": [] }]
```

- The worker does not drop a request that it started.
- A `CreateChecker` or `ChangeOptions` request stops the drop: a request after it does not drop the requests before it.
- A request without `DropOlder` does not drop other requests. A newer request with `DropOlder` can drop it.
- The `Get` requests between the dropped request and the new request use the results of the last check that the worker did.

### `ExtraRefs`

Each item of `ExtraRefs` is an object.

| Field | Type | Content |
| --- | --- | --- |
| `Name` | string | The name of the assembly, without `.dll`. Required. |
| `Url` | string | The URL of the assembly. The worker fetches this URL with no change. Default: `<RefsDirUrl>/<Name>.dll<RefsExtraSuffix>`. |

```js
const ExtraRefs = [
    { Name: "Browser.Dom" },
    { Name: "Fable.Precompiled", Url: "https://example.com/my-library/Fable.Precompiled.dll.txt" },
]
```

To set the URL of an assembly of `Fable.Metadata.coreAssemblies`, add an item with its name and a `Url`. The worker loads each assembly one time.

### `FableLibraryUrl`

The output imports the runtime library from `<FableLibraryUrl>/<module>.js` in JavaScript, and from `<FableLibraryUrl>/<module>.ts` in TypeScript. A final `/` in `FableLibraryUrl` is optional.

```js
worker.postMessage(JSON.stringify(["CreateChecker", { Id: 1, RefsDirUrl: "https://example.com/metadata", Language: "javascript", OtherFSharpOptions: [], FableLibraryUrl: "https://example.com/fable-standalone/dist/fable-library-js" }]))
```

```js
import { length } from "https://example.com/fable-standalone/dist/fable-library-js/List.js";
```

Without `FableLibraryUrl`, the import is `"fable-library-js/List.js"`, or `"fable-library-ts/List.ts"` in TypeScript.

`ChangeOptions` does not change `FableLibraryUrl`. The other languages do not use it.

### `ChangeOptions`

`ChangeOptions` sets the `Language`, the `OtherFSharpOptions` and the `TypedArrays` of the next requests. It replaces the values of `CreateChecker`. If `TypedArrays` is absent, the value is `true`.

```js
worker.postMessage(JSON.stringify(["ChangeOptions", { Id: 3, Language: "python", OtherFSharpOptions: ["--define:MY_DEFINE"] }]))
```

The worker makes a new checker only if the `Language` or the `OtherFSharpOptions` change.

The worker answers `OptionsChanged`. If the language is not supported, or the F# compiler cannot import the assemblies with the new options, it answers `CompilerCrashed` and keeps the previous values.

### `InvalidRequest`

```json
["InvalidRequest", { "Id": 4, "Message": "Cannot decode the request: Error at: `$[1].LineText`\nExpecting a string but instead got: undefined" }]
```

The worker answers `InvalidRequest` in these conditions:

- The message is not a string, or the string is not JSON.
- The name of the request is unknown.
- A required field is absent or has an incorrect type.
- The request is not `CreateChecker` and the compiler is not loaded.

The worker does not do the request.

### `PrecompiledInfo`

| Field | Type | Content |
| --- | --- | --- |
| `CompilerVersion` | string | The `CompilerVersion` of `precompiled_info.json`. |
| `Files` | object[] | One object for each file of `precompiled_info.json`: `Path`, `RootModule` and the optional `OutPath`. |
| `InlineExprHeaders` | string[] | The `InlineExprHeaders` of `precompiled_info.json`. |
| `InlineExprChunkUrls` | string[] | The URL of each `inline_exprs/inline_exprs_<index>.browser.json`, in the order of `InlineExprHeaders`. The worker fetches them during the load. An empty array means no inline expressions: the worker ignores `InlineExprHeaders`, and a call to an inline member of the library gives an error. |

In `precompiled_info.json`, `Files` is an object: each key is a path and each value has `RootModule` and `OutPath`. There, `OutPath` is `null` or `["Some", path]`. Convert it as follows:

```js
const Files = Object.entries(info.Files).map(([Path, { RootModule, OutPath }]) => ({ Path, RootModule, OutPath: OutPath ? OutPath[1] : null }))
const InlineExprChunkUrls = info.InlineExprHeaders.map((_, index) => `https://example.com/my-library/fable_modules/inline_exprs/inline_exprs_${index}.browser.json`)
```

`OutPath` is the path that the output uses to import the file. The [worker tests](test/worker/README.md) have an example in `test/worker/helpers.mjs`.

### F# client

Add `src/Messages.fs` to the project of the client. It has the types of the requests, of the answers and of their content.

`WorkerRequest.Id` and `WorkerAnswer.Id` give the `Id` of a message. `WorkerAnswer.Id` is an `int option`. It is `None` only for an `InvalidRequest` answer to a request that has no readable `Id`.

With `Thoth.Json`, add `src/Worker/Shared.fs` after it. Encode a request with `Encode.Auto.toString`. Decode an answer with `WorkerAnswer.Decoder`, or use `ObservableWorker`.

With `Thoth.Json.Core`, `Thoth.Json.Core.Auto` and `Thoth.Json.JavaScript`, do not add `src/Worker/Shared.fs`:

```fsharp
open Thoth.Json.Core
open Thoth.Json.Core.Auto
open Thoth.Json.JavaScript
open Fable.WebWorker

let requestEncoder = Encode.Auto.generateEncoderCached<WorkerRequest>()
let answerDecoder = Decode.Auto.generateDecoderCached<WorkerAnswer>()

let encode (request: WorkerRequest) : string =
    Encode.toString 0 (requestEncoder request)

let decode (data: string) : Result<WorkerAnswer, string> =
    Decode.fromString answerDecoder data
```

## Precompiled libraries

A precompiled library is the output of `fable precompile`. Only the Fable version that wrote a precompiled library can read it. Run `fable precompile` with the version in `fableVersion`.

With the compiler API:

- Add the name of the precompiled assembly to the `references` of `CreateChecker`.
- Pass an `IPrecompiledInfo` to `ParseAndCheckProject` or `ParseAndCheckFileInProject`. `CreateChecker` does not accept it.
- Pass the same `IPrecompiledInfo` object to each call for the same library. The compiler keeps the inline expressions that it decoded for each object. It decodes a chunk again when `ReadInlineExprsChunk` returns a different text.
- Compare the `CompilerVersion` of `precompiled_info.json` with `manager.Version`. The compiler API does not make this check.

With the worker:

- Add `{ Name: "Fable.Precompiled" }` to the `ExtraRefs` of `CreateChecker`.
- Pass the `PrecompiledInfo` field in `CreateChecker`.
