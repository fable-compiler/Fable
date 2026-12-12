// Clients compile this file without Thoth.Json: it must depend on Fable.Core only
namespace Fable.Standalone

open Fable.Core

[<StringEnum; RequireQualifiedAccess>]
type Glyph =
    | Class
    | Enum
    | Value
    | Variable
    | Interface
    | Module
    | Method
    | Property
    | Field
    | Function
    | Error
    | Event
    | TypeParameter

[<StringEnum; RequireQualifiedAccess>]
type DiagnosticSeverity =
    | Hidden
    | Info
    | Warning
    | Error

type Error =
    {
        FileName: string
        StartLine: int
        StartColumn: int
        EndLine: int
        EndColumn: int
        Message: string
        Severity: DiagnosticSeverity
        /// FCS error number such as "FS0039", or the Fable log tag such as "FABLE"
        Code: string
    }

type Range =
    {
        FileName: string
        StartLine: int
        StartColumn: int
        EndLine: int
        EndColumn: int
    }

[<RequireQualifiedAccess>]
type DeclarationLocation =
    /// The file is the one FCS recorded for the symbol, so it can be a source outside the project
    | Found of Range
    /// A .NET symbol from a referenced assembly, e.g. `System.Math.Abs`
    | External of assembly: string * symbol: string
    | NotFound of reason: string

[<StringEnum; RequireQualifiedAccess>]
type CompletionKind =
    | SuggestedName
    | Field
    | Property
    | Method
    | ExtensionMethod
    | Event
    | Argument
    | CustomOperation
    | Other

type Completion =
    {
        NameInList: string
        /// Text to insert, e.g. with backticks for names that need them
        NameInCode: string
        Glyph: Glyph
        Kind: CompletionKind
        FullName: string
        IsOwnMember: bool
        MinorPriority: int
    }

/// Mirrors FCS `FSharp.Compiler.Text.TextTag`
[<StringEnum; RequireQualifiedAccess>]
type TextTag =
    | ActivePatternCase
    | ActivePatternResult
    | Alias
    | Class
    | Union
    | UnionCase
    | Delegate
    | Enum
    | Event
    | Field
    | Interface
    | Keyword
    | LineBreak
    | Local
    | Record
    | RecordField
    | Method
    | Member
    | ModuleBinding
    | Function
    | Module
    | Namespace
    | NumericLiteral
    | Operator
    | Parameter
    | Property
    | Space
    | StringLiteral
    | Struct
    | TypeParameter
    | Text
    | Punctuation
    | UnknownType
    | UnknownEntity
    | UnresolvedName

type TaggedText =
    {
        Tag: TextTag
        Text: string
    }

/// One signature with its documentation. Overloads come as separate tooltips.
type ToolTip =
    {
        ParamName: string option
        Signature: TaggedText[]
        /// XML doc lines, with the implicit `<summary>` already inserted
        XmlDoc: string[]
        TypeMapping: TaggedText[][]
        Remarks: TaggedText[]
    }

[<StringEnum; RequireQualifiedAccess>]
type TokenColor =
    | Default
    | Keyword
    | Comment
    | Identifier
    | String
    | UpperIdentifier
    | InactiveCode
    | PreprocessorKeyword
    | Number
    | Operator
    | Punctuation

/// A lexical token of one line. Columns are 0-based and the end is exclusive.
type Token =
    {
        StartColumn: int
        EndColumn: int
        Color: TokenColor
        /// FCS token name such as "IDENT" or "STRING_TEXT"
        Name: string
    }

/// Mirrors FCS `SemanticClassificationType`
[<StringEnum; RequireQualifiedAccess>]
type SemanticClass =
    | ReferenceType
    | ValueType
    | UnionCase
    | UnionCaseField
    | Function
    | Property
    | MutableVar
    | Module
    | Namespace
    | Printf
    | ComputationExpression
    | IntrinsicFunction
    | Enumeration
    | Interface
    | TypeArgument
    | Operator
    | DisposableType
    | DisposableTopLevelValue
    | DisposableLocalValue
    | Method
    | ExtensionMethod
    | ConstructorForReferenceType
    | ConstructorForValueType
    | Literal
    | RecordField
    | MutableRecordField
    | RecordFieldAsFunction
    | Exception
    | Field
    | Event
    | Delegate
    | NamedArgument
    | Value
    | LocalValue
    | Type
    | TypeDef
    | Plaintext

type SemanticClassification =
    {
        Range: Range
        Type: SemanticClass
    }

type SymbolUse =
    {
        Range: Range
        IsDefinition: bool
    }

namespace Fable.WebWorker

type FSharpCodeFile =
    {
        Name: string
        Content: string
    }

type PrecompiledFile =
    {
        /// Absolute path of the F# source, as recorded in precompiled_info.json
        Path: string
        RootModule: string
        /// None when the file has no output (only types or inline members)
        OutPath: string option
    }

type PrecompiledInfo =
    {
        CompilerVersion: string
        Files: PrecompiledFile[]
        /// First member name of each inline-expression chunk, from precompiled_info.json
        InlineExprHeaders: string[]
        /// URL of each inline_exprs_<index>.browser.json, in the same order. Leave empty to
        /// compile without inline support: calling an inline member then reports a missing body.
        InlineExprChunkUrls: string[]
    }

type ExtraRef =
    {
        /// Assembly name without .dll
        Name: string
        /// None means <RefsDirUrl>/<Name>.dll<RefsExtraSuffix>
        Url: string option
    }

type CompileStats =
    {
        FCS_checker: float
        FCS_parsing: float
        Fable_transform: float
    }

[<RequireQualifiedAccess>]
module Request =

    type CreateChecker =
        {
            Id: int
            RefsDirUrl: string
            Language: string
            OtherFSharpOptions: string[]
            /// In addition to Fable.Metadata.coreAssemblies. The name of a core assembly sets its URL.
            ExtraRefs: ExtraRef[] option
            /// e.g. add .txt extension to enable gzipping in Github Pages
            RefsExtraSuffix: string option
            /// From `fable precompile`; name its assembly in ExtraRefs as well
            PrecompiledInfo: PrecompiledInfo option
            /// Base of the fable-library imports, for JavaScript and TypeScript only
            FableLibraryUrl: string option
            /// None means true, as in the Fable CLI
            TypedArrays: bool option
        }

    type ChangeOptions =
        {
            Id: int
            Language: string
            OtherFSharpOptions: string[]
            /// None means true, as in the Fable CLI
            TypedArrays: bool option
        }

    type ParseCode =
        {
            Id: int
            Code: string
            /// None means test.fs
            File: string option
            /// true adds the semantic classification of the file to the answer; absent in the JSON means false
            Classify: bool
            /// true drops the older queued requests of the same kind and file, which get Cancelled; absent in the JSON means false
            DropOlder: bool
        }

    type ParseFile =
        {
            Id: int
            File: string
            /// In compilation order
            Files: FSharpCodeFile[]
        }

    type CompileCode =
        {
            Id: int
            Code: string
            /// None means test.fs
            File: string option
            /// true adds the semantic classification of the file to the answer; absent in the JSON means false
            Classify: bool
            /// true drops the older queued requests of the same kind and file, which get Cancelled; absent in the JSON means false
            DropOlder: bool
        }

    type CompileFiles =
        {
            Id: int
            Files: FSharpCodeFile[]
            /// Names of the files to return output for; None or empty means all, the rest are still type-checked
            FilesToEmit: string[] option
        }

    type Tokenize =
        {
            Id: int
            Source: string
            Defines: string[] option
        }

    type GetSemanticClassification =
        {
            Id: int
            /// A file of ParseFile, ParseCode or CompileCode; None means the file of the last ParseCode or CompileCode
            File: string option
        }

    type GetTooltip =
        {
            Id: int
            /// A file of ParseFile, ParseCode or CompileCode; None means the file of the last ParseCode or CompileCode
            File: string option
            Line: int
            Column: int
            LineText: string
        }

    type GetCompletions =
        {
            Id: int
            /// A file of ParseFile, ParseCode or CompileCode; None means the file of the last ParseCode or CompileCode
            File: string option
            Line: int
            Column: int
            LineText: string
        }

    type GetCompletionDescription =
        {
            Id: int
            /// NameInList of an item of the last FoundCompletions answer
            Name: string
        }

    type GetDeclarationLocation =
        {
            Id: int
            /// A file of ParseFile, ParseCode or CompileCode; None means the file of the last ParseCode or CompileCode
            File: string option
            Line: int
            Column: int
            LineText: string
        }

    type GetSymbolUses =
        {
            Id: int
            /// A file of ParseFile, ParseCode or CompileCode; None means the file of the last ParseCode or CompileCode
            File: string option
            Line: int
            Column: int
            LineText: string
        }

[<RequireQualifiedAccess>]
module Answer =

    type Loaded =
        {
            Id: int
            Version: string
        }

    type LoadFailed =
        {
            Id: int
            Message: string
        }

    type OptionsChanged = { Id: int }

    type InvalidRequest =
        {
            /// None when the request has no readable Id
            Id: int option
            Message: string
        }

    type ParsedCode =
        {
            Id: int
            Diagnostics: Fable.Standalone.Error[]
            /// Empty unless the request has Classify
            Classification: Fable.Standalone.SemanticClassification[]
        }

    type CodeCompiled =
        {
            Id: int
            Code: string
            Language: string
            Diagnostics: Fable.Standalone.Error[]
            Stats: CompileStats
            /// Empty unless the request has Classify
            Classification: Fable.Standalone.SemanticClassification[]
        }

    type FilesCompiled =
        {
            Id: int
            /// Output of each emitted file, in the order of FilesToEmit
            Code: string[]
            Language: string
            Diagnostics: Fable.Standalone.Error[]
            Stats: CompileStats
        }

    type CompilerCrashed =
        {
            Id: int
            Message: string
        }

    type Tokenized =
        {
            Id: int
            Lines: Fable.Standalone.Token[][]
        }

    type FileNotParsed =
        {
            Id: int
            File: string
        }

    type FoundSemanticClassification =
        {
            Id: int
            Items: Fable.Standalone.SemanticClassification[]
        }

    type FoundTooltip =
        {
            Id: int
            Tooltips: Fable.Standalone.ToolTip[]
        }

    type FoundCompletions =
        {
            Id: int
            Items: Fable.Standalone.Completion[]
        }

    type FoundCompletionDescription =
        {
            Id: int
            Tooltips: Fable.Standalone.ToolTip[]
        }

    type FoundDeclarationLocation =
        {
            Id: int
            Location: Fable.Standalone.DeclarationLocation
        }

    type FoundSymbolUses =
        {
            Id: int
            Uses: Fable.Standalone.SymbolUse[]
        }

    type Cancelled = { Id: int }

type WorkerRequest =
    | CreateChecker of Request.CreateChecker
    /// Sets the language and the options of the next messages
    | ChangeOptions of Request.ChangeOptions
    | ParseCode of Request.ParseCode
    | ParseFile of Request.ParseFile
    | CompileCode of Request.CompileCode
    | CompileFiles of Request.CompileFiles
    | Tokenize of Request.Tokenize
    | GetSemanticClassification of Request.GetSemanticClassification
    | GetTooltip of Request.GetTooltip
    | GetCompletions of Request.GetCompletions
    /// Tooltips of an item of the last FoundCompletions answer
    | GetCompletionDescription of Request.GetCompletionDescription
    | GetDeclarationLocation of Request.GetDeclarationLocation
    | GetSymbolUses of Request.GetSymbolUses

    member this.Id =
        match this with
        | CreateChecker request -> request.Id
        | ChangeOptions request -> request.Id
        | ParseCode request -> request.Id
        | ParseFile request -> request.Id
        | CompileCode request -> request.Id
        | CompileFiles request -> request.Id
        | Tokenize request -> request.Id
        | GetSemanticClassification request -> request.Id
        | GetTooltip request -> request.Id
        | GetCompletions request -> request.Id
        | GetCompletionDescription request -> request.Id
        | GetDeclarationLocation request -> request.Id
        | GetSymbolUses request -> request.Id

/// Each request gets one answer, which has the Id of the request
type WorkerAnswer =
    | Loaded of Answer.Loaded
    | LoadFailed of Answer.LoadFailed
    | OptionsChanged of Answer.OptionsChanged
    | InvalidRequest of Answer.InvalidRequest
    | ParsedCode of Answer.ParsedCode
    | CodeCompiled of Answer.CodeCompiled
    | FilesCompiled of Answer.FilesCompiled
    | CompilerCrashed of Answer.CompilerCrashed
    | Tokenized of Answer.Tokenized
    /// The answer to a Get request for a file that no ParseCode, ParseFile or CompileCode checked
    | FileNotParsed of Answer.FileNotParsed
    | FoundSemanticClassification of Answer.FoundSemanticClassification
    | FoundTooltip of Answer.FoundTooltip
    | FoundCompletions of Answer.FoundCompletions
    | FoundCompletionDescription of Answer.FoundCompletionDescription
    | FoundDeclarationLocation of Answer.FoundDeclarationLocation
    | FoundSymbolUses of Answer.FoundSymbolUses
    /// The answer to a queued ParseCode or CompileCode that a newer request with DropOlder dropped
    | Cancelled of Answer.Cancelled

    /// None only for an InvalidRequest to a request that has no readable Id
    member this.Id: int option =
        match this with
        | Loaded answer -> Some answer.Id
        | LoadFailed answer -> Some answer.Id
        | OptionsChanged answer -> Some answer.Id
        | InvalidRequest answer -> answer.Id
        | ParsedCode answer -> Some answer.Id
        | CodeCompiled answer -> Some answer.Id
        | FilesCompiled answer -> Some answer.Id
        | CompilerCrashed answer -> Some answer.Id
        | Tokenized answer -> Some answer.Id
        | FileNotParsed answer -> Some answer.Id
        | FoundSemanticClassification answer -> Some answer.Id
        | FoundTooltip answer -> Some answer.Id
        | FoundCompletions answer -> Some answer.Id
        | FoundCompletionDescription answer -> Some answer.Id
        | FoundDeclarationLocation answer -> Some answer.Id
        | FoundSymbolUses answer -> Some answer.Id
        | Cancelled answer -> Some answer.Id
