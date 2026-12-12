# fable-standalone

The Fable compiler, compiled to JavaScript. It compiles F# code to JavaScript, TypeScript, Python, Dart, Rust or Erlang in a browser or in Node.js, without .NET.

## Getting started

This example is an editor that checks the F# code of the user in a Web Worker, and shows the JavaScript output.

The user writes this code:

```fsharp
module Main

let greet name = "Hello " + name
let message = greet "world"
```

The worker answers `ParsedCode` with the errors and the semantic classification of the code, then `CodeCompiled` with the output:

```js
["ParsedCode", { "Id": 2, "Diagnostics": [], "Classification": [{ "Range": { "FileName": "Main.fs", "StartLine": 3, "StartColumn": 4, "EndLine": 3, "EndColumn": 9 }, "Type": "function" }, ...] }]
["CodeCompiled", { "Id": 3, "Code": "export function greet(name) {\n    return \"Hello \" + name;\n}\n...", "Language": "javascript", "Diagnostics": [], "Stats": { ... }, "Classification": [] }]
```

Start the worker, load the compiler, then send the code of the user:

```js
const worker = new Worker("https://example.com/fable-standalone/dist/worker.min.js")
const waiting = new Map()
let lastId = 0

worker.addEventListener("message", (event) => {
    const [name, fields] = JSON.parse(event.data)
    waiting.get(fields.Id)?.([name, fields])
    waiting.delete(fields.Id)
})

function send(name, fields) {
    const Id = ++lastId
    worker.postMessage(JSON.stringify([name, { Id, ...fields }]))
    return new Promise((resolve) => waiting.set(Id, resolve))
}

await send("CreateChecker", { RefsDirUrl: "https://example.com/fable-metadata/lib", Language: "javascript", OtherFSharpOptions: [] })

// At each change of the code
const [, checked] = await send("ParseCode", { Code: code, File: "Main.fs", Classify: true, DropOlder: true })

// When the user asks for the output
const [, compiled] = await send("CompileCode", { Code: code, File: "Main.fs" })
```

## Package content

| Path | Content |
| --- | --- |
| `dist/worker.min.js` | The Web Worker. It loads `bundle.min.js` from its own directory. |
| `dist/bundle.min.js` | The compiler. It sets the global `__FABLE_STANDALONE__`. Refer to [Compiler API](#compiler-api). |
| `dist/fable-library-js/` | The JavaScript runtime library that the output imports. |
| `src/Messages.fs` | The F# types of the worker messages. It depends on `Fable.Core` only. |
| `src/Interfaces.fs` | The F# types of the compiler API. It uses the types of `src/Messages.fs`. |
| `src/Worker/Shared.fs` | The `Thoth.Json` decoders of the worker messages, and `ObservableWorker`. |
| `package.json` | `fableVersion` is the version of Fable that the compiler is built from. |

The compiler reads .NET assemblies. They are in the `lib` directory of the `@fable-org/fable-metadata` package.

## Messages

`worker.min.js` is a classic worker. Do not start it with `type: "module"`.

The worker receives and sends strings. Each string is the JSON of an array with two items, the name of the message and an object with its fields:

```js
worker.postMessage(JSON.stringify(["Tokenize", { Id: 4, Source: "let a = 1" }]))
```

- Each request has an `Id`, which is an integer. You select the value.
- Each request gets one answer, with the `Id` of the request.
- The answers come in the order of the requests.
- In a request, an optional field can be absent or `null`. The worker ignores the keys that it does not know.
- In an answer, a field that has no value is absent.
- Lines are 1-based and columns are 0-based, in the requests and in the answers.
- A **file** is an object with the strings `Name` and `Content`.

The F# types of the messages are `WorkerRequest` and `WorkerAnswer` in `src/Messages.fs`. Refer to [F# client](#f-client).

## Requests

Send `CreateChecker` first. The other requests use the compiler that it loads.

| Request | Answer | Action |
| --- | --- | --- |
| [`CreateChecker`](#createchecker) | `Loaded` or `LoadFailed` | Loads the compiler and the assemblies. |
| [`ChangeOptions`](#changeoptions) | `OptionsChanged` | Sets the language and the options of the next requests. |
| [`ParseCode`](#parsecode) | `ParsedCode` or `Cancelled` | Checks one file. |
| [`ParseFile`](#parsefile) | `ParsedCode` | Checks one file of a project. |
| [`CompileCode`](#compilecode) | `CodeCompiled` or `Cancelled` | Checks and compiles one file. |
| [`CompileFiles`](#compilefiles) | `FilesCompiled` | Checks and compiles a project. |
| [`Tokenize`](#tokenize) | `Tokenized` | Gives the lexical tokens of a source. |
| [`GetSemanticClassification`](#getsemanticclassification) | `FoundSemanticClassification` or `FileNotParsed` | Gives the semantic classification of a checked file. |
| [`GetTooltip`](#gettooltip) | `FoundTooltip` or `FileNotParsed` | Gives the tooltips at a position. |
| [`GetCompletions`](#getcompletions) | `FoundCompletions` or `FileNotParsed` | Gives the completions at a position. |
| [`GetCompletionDescription`](#getcompletiondescription) | `FoundCompletionDescription` | Gives the tooltips of a completion. |
| [`GetDeclarationLocation`](#getdeclarationlocation) | `FoundDeclarationLocation` or `FileNotParsed` | Gives the declaration of the symbol at a position. |
| [`GetSymbolUses`](#getsymboluses) | `FoundSymbolUses` or `FileNotParsed` | Gives the uses of the symbol at a position. |

Each request can also get one of these answers:

| Answer | Condition |
| --- | --- |
| [`InvalidRequest`](#invalidrequest) | The worker cannot decode the request, or the compiler is not loaded. |
| [`CompilerCrashed`](#compilercrashed) | The compiler is loaded and the request fails. |

A **checked file** is the `File` of a `ParseCode`, `ParseFile` or `CompileCode` request. The worker keeps the results of the last check of each checked file. The `Get` requests use these results.

### `CreateChecker`

Loads the compiler and the assemblies, and sets the language and the options.

Fields:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `RefsDirUrl` | string | required | The URL of the directory that has the assemblies, such as the `lib` directory of `@fable-org/fable-metadata`. A final `/` is optional. |
| `Language` | string | required | A name from [Languages](#languages). |
| `OtherFSharpOptions` | string[] | required | The options of the F# compiler, such as `--define:MY_DEFINE`. |
| `ExtraRefs` | object[] | none | The assemblies to load in addition to the core assemblies. Refer to [`ExtraRefs`](#extrarefs). |
| `RefsExtraSuffix` | string | none | A suffix for the URLs that the worker makes from `RefsDirUrl`. |
| `PrecompiledInfo` | object | none | A precompiled library. Refer to [Precompiled libraries](#precompiled-libraries). |
| `FableLibraryUrl` | string | `fable-library-js` or `fable-library-ts` | The base of the imports of the runtime library, in JavaScript and TypeScript. Refer to [`FableLibraryUrl`](#fablelibraryurl). |
| `TypedArrays` | boolean | `true` | `true`: the output uses JavaScript typed arrays for the numeric arrays. `false`: it uses `Array`. |

The worker answers [`Loaded`](#loaded) or [`LoadFailed`](#loadfailed).

The worker keeps the requests that it receives during the load, and does them after `Loaded` or `LoadFailed`.

`OtherFSharpOptions`:

- The worker adds the defines `FABLE_STANDALONE`, `FABLE_COMPILER`, `FABLE_COMPILER_6` and the define of the language, such as `FABLE_COMPILER_JAVASCRIPT`.
- `--define:DEBUG` also sets `Fable.Core.Compiler.debugMode`.
- Fable options such as `--typedArrays` have no effect.

You can send `CreateChecker` again after `Loaded`, for example to use other assemblies:

| Answer | State of the worker |
| --- | --- |
| `Loaded` | The worker uses the fields of the new request. It discards the results of the checked files and the completions. The default `File` of the `Get` requests is `test.fs` again. |
| `LoadFailed` | The worker keeps the state that it had before the request. |

#### `ExtraRefs`

The worker loads the core assemblies, which are in `Fable.Metadata.coreAssemblies`, and the assemblies of `ExtraRefs`. It fetches each assembly one time.

Each item of `ExtraRefs` is an object:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `Name` | string | required | The name of the assembly, without `.dll`. |
| `Url` | string | `<RefsDirUrl>/<Name>.dll<RefsExtraSuffix>` | The URL of the assembly. The worker uses it with no change. |

To set the URL of a core assembly, add an item with its name and a `Url`:

```js
const ExtraRefs = [
    { Name: "Browser.Dom" },
    { Name: "FSharp.Core", Url: "https://cdn.example.com/fsharp-core/FSharp.Core.dll" },
]
```

#### `FableLibraryUrl`

The output imports the runtime library from `<FableLibraryUrl>/<module>.js` in JavaScript, and from `<FableLibraryUrl>/<module>.ts` in TypeScript. A final `/` is optional. The other languages ignore `FableLibraryUrl`.

With `FableLibraryUrl` set to `https://example.com/fable-standalone/dist/fable-library-js`, an import is:

```js
import { length } from "https://example.com/fable-standalone/dist/fable-library-js/List.js";
```

### `ChangeOptions`

Sets the language and the options of the next requests. They replace the values of `CreateChecker`.

Fields:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `Language` | string | required | A name from [Languages](#languages). |
| `OtherFSharpOptions` | string[] | required | The options of the F# compiler, as in [`CreateChecker`](#createchecker). |
| `TypedArrays` | boolean | `true` | As in [`CreateChecker`](#createchecker). |

The worker answers [`OptionsChanged`](#optionschanged).

- The worker keeps the `FableLibraryUrl` of `CreateChecker`.
- The worker keeps the results of the checked files. A `Get` request uses the options of the check.
- The worker makes a new checker only if the language or `OtherFSharpOptions` change.
- If the language is not supported, or the F# compiler cannot import the assemblies with the new options, the worker answers `CompilerCrashed` and keeps the previous values.

### `ParseCode`

Checks one file.

Fields:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `Code` | string | required | The F# source. |
| `File` | string | `test.fs` | The name of the file. It must end with `.fs` or `.fsx`. An empty string means `test.fs`. |
| `Classify` | boolean | `false` | `true`: the answer has the semantic classification of the file. |
| `DropOlder` | boolean | `false` | `true`: the worker drops the older `ParseCode` requests for the same `File` in its queue. Refer to [`DropOlder`](#dropolder). |

The worker answers [`ParsedCode`](#parsedcode), or [`Cancelled`](#cancelled) if a newer request drops this one.

The results of the check replace the results of `File`. `File` is the default `File` of the next `Get` requests.

#### `DropOlder`

A `ParseCode` request with `DropOlder` set to `true` drops the older `ParseCode` requests for the same `File` in the queue of the worker. A `CompileCode` request with `DropOlder` drops the older `CompileCode` requests for the same `File` in the same way.

If the worker did not start request 5 when request 6 comes, it answers:

```js
["Cancelled", { "Id": 5 }]
["ParsedCode", { "Id": 6, "Diagnostics": [], "Classification": [] }]
```

To these requests:

```js
worker.postMessage(JSON.stringify(["ParseCode", { Id: 5, Code: "module Main\nlet a = 1", File: "Main.fs" }]))
worker.postMessage(JSON.stringify(["ParseCode", { Id: 6, Code: "module Main\nlet a = 12", File: "Main.fs", DropOlder: true }]))
```

- A request without `File`, or with an empty `File`, is for `test.fs`.
- The worker answers `Cancelled` to each dropped request, in the order of the requests.
- The worker does not drop a request that it started.
- A request after a `CreateChecker` or a `ChangeOptions` does not drop the requests before it.
- A request without `DropOlder` does not drop other requests.

### `ParseFile`

Checks one file of a project.

Fields:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `File` | string | required | The `Name` of the file to check. It must be the `Name` of an item of `Files`. |
| `Files` | file[] | required | The files of the project, in the order of compilation. |

The worker answers [`ParsedCode`](#parsedcode), with an empty `Classification`.

The results of the check replace the results of `File`.

### `CompileCode`

Checks and compiles one file.

Fields:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `Code` | string | required | The F# source. |
| `File` | string | `test.fs` | The name of the file. It must end with `.fs` or `.fsx`. An empty string means `test.fs`. |
| `Classify` | boolean | `false` | `true`: the answer has the semantic classification of the file. |
| `DropOlder` | boolean | `false` | `true`: the worker drops the older `CompileCode` requests for the same `File` in its queue. Refer to [`DropOlder`](#dropolder). |

The worker answers [`CodeCompiled`](#codecompiled), or [`Cancelled`](#cancelled) if a newer request drops this one.

The results of the check replace the results of `File`, also if the code has errors. `File` is the default `File` of the next `Get` requests.

### `CompileFiles`

Checks and compiles a project.

Fields:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `Files` | file[] | required | The files of the project, in the order of compilation. A file with an empty `Name` is `test<index>.fs`, with a 0-based index. |
| `FilesToEmit` | string[] | all the files | The `Name` of each file to compile. The worker checks all the files. An empty array means all the files. |

The worker answers [`FilesCompiled`](#filescompiled).

The worker does not keep the results. To send `Get` requests for a file of a project, send `ParseFile`.

### `Tokenize`

Gives the lexical tokens of a source.

Fields:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `Source` | string | required | The F# source. |
| `Defines` | string[] | none | The symbols that are defined for `#if`. |

The worker answers [`Tokenized`](#tokenized).

### `GetSemanticClassification`

Gives the semantic classification of a checked file.

Fields:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `File` | string | the last `File` of `ParseCode` or `CompileCode`, or `test.fs` | A checked file. An empty string means the default. |

The worker answers [`FoundSemanticClassification`](#foundsemanticclassification), or [`FileNotParsed`](#filenotparsed) if the file is not a checked file.

### `GetTooltip`

Gives the tooltips of the symbol at a position.

Fields:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `File` | string | the last `File` of `ParseCode` or `CompileCode`, or `test.fs` | A checked file. An empty string means the default. |
| `Line` | integer | required | The 1-based line. |
| `Column` | integer | required | The 0-based column. A column from the first character of an identifier to the position after its last character gives this identifier. |
| `LineText` | string | required | The full text of the line. |

The worker answers [`FoundTooltip`](#foundtooltip), or [`FileNotParsed`](#filenotparsed) if the file is not a checked file.

### `GetCompletions`

Gives the completions at a position.

Fields:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `File` | string | the last `File` of `ParseCode` or `CompileCode`, or `test.fs` | A checked file. An empty string means the default. |
| `Line` | integer | required | The 1-based line. |
| `Column` | integer | required | The 0-based position of the cursor. The text before it is the prefix to complete. |
| `LineText` | string | required | The full text of the line. |

The worker answers [`FoundCompletions`](#foundcompletions), or [`FileNotParsed`](#filenotparsed) if the file is not a checked file.

The worker keeps the items of the last `FoundCompletions` answer for `GetCompletionDescription`. A `FileNotParsed` answer does not change them.

### `GetCompletionDescription`

Gives the tooltips of an item of the last `FoundCompletions` answer.

Fields:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `Name` | string | required | The `NameInList` of the item. |

The worker answers [`FoundCompletionDescription`](#foundcompletiondescription).

- If no item has the `Name`, `Tooltips` is empty.
- If two items have the same `NameInList`, the worker uses the first.

### `GetDeclarationLocation`

Gives the declaration of the symbol at a position.

Fields:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `File` | string | the last `File` of `ParseCode` or `CompileCode`, or `test.fs` | A checked file. An empty string means the default. |
| `Line` | integer | required | The 1-based line. |
| `Column` | integer | required | The 0-based column, as in [`GetTooltip`](#gettooltip). |
| `LineText` | string | required | The full text of the line. |

The worker answers [`FoundDeclarationLocation`](#founddeclarationlocation), or [`FileNotParsed`](#filenotparsed) if the file is not a checked file.

### `GetSymbolUses`

Gives the uses of the symbol at a position, in the same file.

Fields:

| Field | Type | Default | Content |
| --- | --- | --- | --- |
| `File` | string | the last `File` of `ParseCode` or `CompileCode`, or `test.fs` | A checked file. An empty string means the default. |
| `Line` | integer | required | The 1-based line. |
| `Column` | integer | required | The 0-based column, as in [`GetTooltip`](#gettooltip). |
| `LineText` | string | required | The full text of the line. |

The worker answers [`FoundSymbolUses`](#foundsymboluses), or [`FileNotParsed`](#filenotparsed) if the file is not a checked file.

## Answers

Each answer has the `Id` of its request. The types of the fields are in [Types](#types).

### `Loaded`

The answer to a `CreateChecker` that succeeds.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Version` | string | The version of Fable. It is the `fableVersion` of `package.json`. |

### `LoadFailed`

The answer to a `CreateChecker` that fails.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Message` | string | The cause of the failure. |

For example:

```js
["LoadFailed", { "Id": 1, "Message": "Cannot load FSharp.Core.dll from https://example.com/fable-metadata/lib/FSharp.Core.dll: 404 Not Found" }]
```

The worker answers `LoadFailed` in these conditions:

- It cannot fetch an assembly. The message has the assembly name, the URL, and the HTTP status or the network error.
- A response is not an assembly. The message has the assembly name and the URL.
- The F# compiler cannot import the assemblies. The message starts with `Cannot import the assemblies`. Examples: an assembly that is not complete, a `Name` that ends with `.dll`, a `-r:` option for an assembly that is not loaded.
- The language is not supported.
- `PrecompiledInfo` is from another Fable version. The message has the two versions.
- It cannot fetch an item of `InlineExprChunkUrls`. The message has the URL, and the HTTP status or the network error.
- A response for an item of `InlineExprChunkUrls` is not a JSON array. The message has the URL and the cause.
- `InlineExprChunkUrls` is not empty and does not have one URL for each item of `InlineExprHeaders`.

After a `LoadFailed` answer to the first `CreateChecker`, the compiler is not loaded. Send `CreateChecker` again.

### `OptionsChanged`

The answer to a `ChangeOptions` that succeeds.

Fields: none.

### `InvalidRequest`

The answer to a request that the worker does not do.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Id` | integer | The `Id` of the request. It is absent if the worker cannot read the `Id`. |
| `Message` | string | The cause. |

For example:

```js
["InvalidRequest", { "Id": 4, "Message": "Cannot decode the request: Error at: `$[1].LineText`\nExpecting a string but instead got: undefined" }]
```

The worker answers `InvalidRequest` in these conditions:

- The message is not a string, or the string is not JSON.
- The name of the request is unknown.
- A required field is absent or has an incorrect type.
- The request is not `CreateChecker` and the compiler is not loaded.

### `ParsedCode`

The answer to `ParseCode` and `ParseFile`.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Diagnostics` | `Error[]` | The errors and the warnings. |
| `Classification` | `SemanticClassification[]` | The semantic classification of the file if the request has `Classify` set to `true`. Otherwise, an empty array. |

### `CodeCompiled`

The answer to `CompileCode`.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Code` | string | The output. It is empty if `Diagnostics` has an F# error. |
| `Language` | string | The `Language` of the last `CreateChecker` or `ChangeOptions` request. |
| `Diagnostics` | `Error[]` | The errors and the warnings of F# and of Fable. |
| `Stats` | object | The durations in milliseconds. Refer to [`Stats`](#stats). |
| `Classification` | `SemanticClassification[]` | The semantic classification of the file if the request has `Classify` set to `true`. Otherwise, an empty array. |

The compilation succeeds if no item of `Diagnostics` has the `Severity` `"error"`. An error from Fable has the `Code` `"FABLE"`, or `"EXCEPTION"` for an exception in the compiler. With an error from Fable, `Code` can have output.

### `FilesCompiled`

The answer to `CompileFiles`.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Code` | string[] | The output of each file of `FilesToEmit`, in the same order. It is an empty array if `Diagnostics` has an F# error. |
| `Language` | string | The `Language` of the last `CreateChecker` or `ChangeOptions` request. |
| `Diagnostics` | `Error[]` | The errors and the warnings of F# and of Fable. |
| `Stats` | object | The durations in milliseconds. Refer to [`Stats`](#stats). |

#### `Stats`

`Stats` has these fields:

| Field | Type | Content |
| --- | --- | --- |
| `FCS_checker` | number | The time to make the checker and import the assemblies. |
| `FCS_parsing` | number | The time to check the code. |
| `Fable_transform` | number | The time to compile the checked code. |

### `CompilerCrashed`

The answer to a request that fails after the load.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Message` | string | The error message and the stack trace. |

### `Tokenized`

The answer to `Tokenize`.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Lines` | `Token[][]` | The tokens of each line of `Source`. |

### `FileNotParsed`

The answer to a `Get` request for a file that is not a checked file.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `File` | string | The name of the file. If the request has no `File`, it is the default `File`. |

### `FoundSemanticClassification`

The answer to `GetSemanticClassification`.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Items` | `SemanticClassification[]` | The classified ranges of the file. |

### `FoundTooltip`

The answer to `GetTooltip`.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Tooltips` | `ToolTip[]` | One tooltip for each overload. |

### `FoundCompletions`

The answer to `GetCompletions`.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Items` | `Completion[]` | The completions. |

### `FoundCompletionDescription`

The answer to `GetCompletionDescription`.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Tooltips` | `ToolTip[]` | The tooltips of the completion. |

### `FoundDeclarationLocation`

The answer to `GetDeclarationLocation`.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Location` | `DeclarationLocation` | The declaration. |

### `FoundSymbolUses`

The answer to `GetSymbolUses`.

Fields:

| Field | Type | Content |
| --- | --- | --- |
| `Uses` | `SymbolUse[]` | The uses of the symbol in the file, with its definition. |

### `Cancelled`

The answer to a `ParseCode` or `CompileCode` that a newer request dropped. Refer to [`DropOlder`](#dropolder).

Fields: none.

## Types

The answers use the types of the `Fable.Standalone` namespace in `src/Messages.fs`. In the JSON:

- A type with `[<StringEnum>]` is a string: the name of the case with a lowercase first letter, such as `"error"` or `"inactiveCode"`.
- A union is an array of the case name and the fields, such as `["Found", { "FileName": "Main.fs", ... }]`.
- A field with the value `None` is absent.

The types have these fields:

| Type | Fields |
| --- | --- |
| `Error` | `FileName`, `StartLine`, `StartColumn`, `EndLine`, `EndColumn`, `Message`, `Severity` (`"hidden"`, `"info"`, `"warning"` or `"error"`), `Code` (an F# error number such as `"FS0039"`, `"FABLE"` or `"EXCEPTION"`) |
| `Range` | `FileName`, `StartLine`, `StartColumn`, `EndLine`, `EndColumn` |
| `SemanticClassification` | `Range`, `Type` (a `SemanticClass` such as `"function"`) |
| `Token` | `StartColumn`, `EndColumn` (exclusive), `Color` (a `TokenColor` such as `"keyword"`), `Name` (an F# token name such as `"IDENT"`) |
| `ToolTip` | `ParamName` (optional), `Signature` (`TaggedText[]`), `XmlDoc` (string[]), `TypeMapping` (`TaggedText[][]`), `Remarks` (`TaggedText[]`) |
| `TaggedText` | `Tag` (a `TextTag` such as `"keyword"`), `Text` |
| `Completion` | `NameInList`, `NameInCode` (with backticks if the name needs them), `Glyph`, `Kind`, `FullName`, `IsOwnMember`, `MinorPriority` |
| `SymbolUse` | `Range`, `IsDefinition` |
| `DeclarationLocation` | `["Found", Range]`, `["External", assembly, symbol]` for a symbol of a referenced assembly, or `["NotFound", reason]` |

## Languages

`Language` is one of these names. The names are not case-sensitive.

| Language | Names |
| --- | --- |
| JavaScript | `javascript`, `js` |
| TypeScript | `typescript`, `ts` |
| Python | `python`, `py` |
| Dart | `dart` |
| Rust | `rust`, `rs` |
| Erlang | `beam`, `erlang` |

## Precompiled libraries

A precompiled library is the output of `fable precompile`. Run `fable precompile` with the Fable version in the `fableVersion` of `package.json`.

With the worker, add these fields to `CreateChecker`:

- `ExtraRefs`: an item with the `Name` `Fable.Precompiled` and the URL of `fable_modules/Fable.Precompiled.dll`.
- `PrecompiledInfo`: the content of `fable_modules/precompiled_info.json`.

`PrecompiledInfo` has these fields:

| Field | Type | Content |
| --- | --- | --- |
| `CompilerVersion` | string | The `CompilerVersion` of `precompiled_info.json`. |
| `Files` | object[] | One object for each file of `precompiled_info.json`, with `Path`, `RootModule` and the optional `OutPath`. `OutPath` is the path that the output uses to import the file. |
| `InlineExprHeaders` | string[] | The `InlineExprHeaders` of `precompiled_info.json`. |
| `InlineExprChunkUrls` | string[] | The URL of each `fable_modules/inline_exprs/inline_exprs_<index>.browser.json`, in the order of `InlineExprHeaders`. With an empty array, a call to an inline member of the library gives an error. |

Make `PrecompiledInfo` from `precompiled_info.json`, for a library at `https://example.com/my-library/`:

```js
const base = "https://example.com/my-library/"
const info = await (await fetch(base + "fable_modules/precompiled_info.json")).json()

const PrecompiledInfo = {
    CompilerVersion: info.CompilerVersion,
    Files: Object.entries(info.Files).map(([Path, { RootModule, OutPath }]) => ({
        Path,
        RootModule,
        OutPath: OutPath ? new URL(OutPath[1], base).href : null,
    })),
    InlineExprHeaders: info.InlineExprHeaders,
    InlineExprChunkUrls: info.InlineExprHeaders.map((_, index) => `${base}fable_modules/inline_exprs/inline_exprs_${index}.browser.json`),
}
```

With the compiler API:

- Add `Fable.Precompiled` to the `references` of `CreateChecker`.
- Give an `IPrecompiledInfo` to `ParseAndCheckProject` or `ParseAndCheckFileInProject`. Its `DllPath` is `Fable.Precompiled.dll`.
- Give the same `IPrecompiledInfo` object to each call for the same library. The compiler decodes a chunk again when `ReadInlineExprsChunk` returns another text.
- Check that the `CompilerVersion` of `precompiled_info.json` is `manager.Version`.

## F# client

Add `src/Messages.fs` to the project of the client. It has the types of the requests and of the answers.

`WorkerRequest.Id` and `WorkerAnswer.Id` give the `Id` of a message. `WorkerAnswer.Id` is an `int option`, which is `None` only for an `InvalidRequest` to a request that has no readable `Id`.

With `Thoth.Json`, add `src/Worker/Shared.fs` after `src/Messages.fs`. Encode a request with `Encode.Auto.toString`. Decode an answer with `WorkerAnswer.Decoder`, or use `ObservableWorker`.

With `Thoth.Json.Core`, `Thoth.Json.Core.Auto` and `Thoth.Json.JavaScript`, do not add `src/Worker/Shared.fs`. Encode and decode the messages as follows:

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

## Compiler API

`__FABLE_STANDALONE__.init()` returns an `IFableManager`, which is in `src/Interfaces.fs`.

This function compiles one F# file to JavaScript, and returns the output and the diagnostics:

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
- `readAllBytes` gets an assembly name with `.dll`, and returns the bytes of the assembly.
- The first argument of `CompileToTargetAst` is the base of the imports of the runtime library.
- The last argument of `CreateChecker` and of `CompileToTargetAst` is the language. The two must be the same. Refer to [Languages](#languages).
