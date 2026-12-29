module Fable.Cli.Main

open System
open System.Collections.Concurrent
open System.Collections.Generic
open System.Xml.Linq
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.SourceCodeServices
open FSharp.Compiler.Symbols

open Fable
open Fable.AST
open Fable.Transforms
open Fable.Transforms.State
open Fable.Compiler
open Fable.Compiler.ProjectCracker
open Fable.Compiler.Util

module Util =
    type PathResolver with

        static member Dummy =
            { new PathResolver with
                member _.TryPrecompiledOutPath(_sourceDir, _relativePath) = None

                member _.GetOrAddDeduplicateTargetDir(_importDir, _addTargetDir) = ""
            }

    let isImplementationFile (fileName: string) =
        fileName.EndsWith(".fs", StringComparison.Ordinal)
        || fileName.EndsWith(".fsx", StringComparison.Ordinal)

    let caseInsensitiveSet (items: string seq) : ISet<string> =
        let s = HashSet(items)

        for i in items do
            s.Add(i) |> ignore

        s :> _

    let splitVersion (version: string) =
        match Version.TryParse(version) with
        | true, v -> v.Major, v.Minor, v.Revision
        | _ -> 0, 0, 0

    // let checkFableCoreVersion (checkedProject: FSharpCheckProjectResults) =
    //     for ref in checkedProject.ProjectContext.GetReferencedAssemblies() do
    //         if ref.SimpleName = "Fable.Core" then
    //             let version = System.Text.RegularExpressions.Regex.Match(ref.QualifiedName, @"Version=(\d+\.\d+\.\d+)")
    //             let expectedMajor, expectedMinor, _ = splitVersion Literals.CORE_VERSION
    //             let actualMajor, actualMinor, _ = splitVersion version.Groups.[1].Value
    //             if not(actualMajor = expectedMajor && actualMinor = expectedMinor) then
    //                 failwithf "Fable.Core v%i.%i detected, expecting v%i.%i" actualMajor actualMinor expectedMajor expectedMinor
    //             // else printfn "Fable.Core version matches"

    let formatException file ex =
        let rec innerStack (ex: Exception) =
            if isNull ex.InnerException then
                ex.StackTrace
            else
                innerStack ex.InnerException

        let stack = innerStack ex
        $"[ERROR] %s{file}{Log.newLine}%s{ex.Message}{Log.newLine}%s{stack}"

    let formatLog rootDir (log: LogEntry) =
        match log.FileName with
        | None -> log.Message
        | Some file ->
            // Add ./ to make sure VS Code terminal recognises this as a clickable path
            let file =
                "."
                + IO.Path.DirectorySeparatorChar.ToString()
                + IO.Path.GetRelativePath(rootDir, file)

            let severity =
                match log.Severity with
                | Severity.Warning -> "warning"
                | Severity.Error -> "error"
                | Severity.Info -> "info"

            // MSBuild-style `<severity> <code>`: the code carries the FABLE prefix, so it replaces the tag
            let tag =
                match log.Code with
                | Some code -> code
                | None -> log.Tag

            match log.Range with
            | Some r ->
                $"%s{file}(%i{r.start.line},%i{r.start.column}): (%i{r.``end``.line},%i{r.``end``.column}) %s{severity} %s{tag}: %s{log.Message}"
            | None -> $"%s{file}(1,1): %s{severity} %s{tag}: %s{log.Message}"

    let logErrors rootDir (logs: LogEntry seq) =
        logs
        |> Seq.filter (fun log -> log.Severity = Severity.Error)
        |> Seq.iter (fun log -> Log.error (formatLog rootDir log))

    let getOutPath (cliArgs: CliArgs) pathResolver file =
        match cliArgs.CompilerOptions.Language with
        // For Python we must have an outDir since all compiled files must be inside the same subdir, so if `outDir` is not
        // set we set `outDir` to the directory of the project file being compiled.
        | Python ->
            let fileExt = cliArgs.CompilerOptions.FileExtension
            let projDir = IO.Path.GetDirectoryName cliArgs.ProjectFile

            let outDir =
                match cliArgs.OutDir with
                | Some outDir -> outDir
                | None -> IO.Path.GetDirectoryName cliArgs.ProjectFile

            let absPath =
                let absPath = Imports.getTargetAbsolutePath pathResolver file projDir outDir

                let fileName = IO.Path.GetFileName(file)

                let modules =
                    absPath
                        .Substring(outDir.Length, absPath.Length - outDir.Length - fileName.Length)
                        .Trim([| '/'; '\\' |])
                        .Split([| '/'; '\\' |])
                    |> Array.map (fun m ->
                        match m with
                        | "." -> ""
                        | m -> m.Replace(".", "_")
                    )
                    |> IO.Path.Join

                let fileName = fileName |> Pipeline.Python.getTargetPath cliArgs

                IO.Path.Join(outDir, modules, fileName)

            Path.ChangeExtension(absPath, fileExt)
        | Beam ->
            let fileExt = cliArgs.CompilerOptions.FileExtension

            // An Erlang module's file name must match the `-module` atom it declares, so the
            // output file is named after the module, not after the F# source file.
            let fileName = Pipeline.Beam.moduleName cliArgs file + fileExt

            if Naming.isInFableModules file then
                // Package and library sources in fable_modules: each package is its own OTP app,
                // rooted at fable_modules/<dep>/, and its modules go in that app's src/.
                //
                // The subdirectory a source sits in is already encoded in the module name
                // (`Sinks/Universal.fs` -> `..._sinks_universal`), so an app is always flat.
                // Mirroring the subdirectory here would write to `<dep>/Sinks/src/`, which is not
                // part of any app: `{project_app_dirs, [".", "fable_modules/*"]}` does not reach
                // it, rebar3 compiles nothing there and says nothing, and the module surfaces as
                // `undef` at runtime.
                let projDir = IO.Path.GetDirectoryName cliArgs.ProjectFile

                let outDir =
                    match cliArgs.OutDir with
                    | Some outDir -> outDir
                    | None -> projDir

                let absPath = Imports.getTargetAbsolutePath pathResolver file projDir outDir
                let dir = IO.Path.GetDirectoryName(absPath)
                let segments = dir.Split([| '/'; '\\' |])

                let appDir =
                    // The app directory is the one segment below fable_modules; take the last
                    // fable_modules in the path so a nested one wins over any in the outDir above.
                    match segments |> Array.tryFindIndexBack ((=) Naming.fableModules) with
                    | Some i when i + 1 < segments.Length ->
                        String.Join(string IO.Path.DirectorySeparatorChar, segments.[.. i + 1])
                    | _ ->
                        // Falling back to `dir` here would silently reinstate the very layout this
                        // branch exists to avoid, and the only symptom would be `undef` at runtime.
                        Fable.FableError(
                            $"Cannot locate the OTP app directory for {file}: expected output path {dir} "
                            + $"to contain a '{Naming.fableModules}/<package>' segment"
                        )
                        |> raise

                IO.Path.Combine(appDir, "src", fileName)
            else
                // Project files: go into src/ so rebar3 picks them up
                match cliArgs.OutDir with
                | Some outDir -> IO.Path.Combine(IO.Path.GetFullPath outDir, "src", fileName)
                | None ->
                    let projDir = IO.Path.GetDirectoryName cliArgs.ProjectFile
                    IO.Path.Combine(projDir, "src", fileName)

        | lang ->
            let changeExtension path fileExt =
                match lang with
                | JavaScript
                | TypeScript ->
                    let isInFableModules = Naming.isInFableModules file

                    File.changeExtensionButUseDefaultExtensionInFableModules lang isInFableModules path fileExt
                | _ -> Path.ChangeExtension(path, fileExt)

            let fileExt = cliArgs.CompilerOptions.FileExtension

            match cliArgs.OutDir with
            | Some outDir ->
                let projDir = IO.Path.GetDirectoryName cliArgs.ProjectFile

                let absPath = Imports.getTargetAbsolutePath pathResolver file projDir outDir

                changeExtension absPath fileExt
            | None -> changeExtension file fileExt

    let compileFile (com: CompilerImpl) (cliArgs: CliArgs) pathResolver isSilent =
        async {
            let fileName = (com :> Compiler).CurrentFile

            try
                let outPath = getOutPath cliArgs pathResolver fileName

                // ensure directory exists
                let dir = IO.Path.GetDirectoryName outPath

                if not (IO.Directory.Exists dir) then
                    IO.Directory.CreateDirectory dir |> ignore

                let! hasOutput = Pipeline.compileFile com cliArgs pathResolver isSilent outPath

                return
                    Ok
                        {|
                            File = fileName
                            OutPath = outPath
                            HasOutput = hasOutput
                            Logs = com.Logs
                            InlineExprs = Array.empty<string * InlineExpr>
                            WatchDependencies = com.WatchDependencies
                            SignatureDependencies = com.SignatureDependencies
                        |}
            with e ->
                return
                    Error
                        {|
                            File = fileName
                            Exception = e
                        |}
        }

module FileWatcherUtil =
    let getCommonBaseDir (files: string list) =
        let withTrailingSep d =
            $"%s{d}%c{IO.Path.DirectorySeparatorChar}"

        files
        // FCS may add files in temporary dirs to resolve nuget references in scripts
        // See https://github.com/fable-compiler/Fable/pull/2725#issuecomment-1015123642
        |> List.filter (fun file ->
            not (
                file.EndsWith(".fsproj.fsx", StringComparison.Ordinal)
                // It looks like latest F# compiler puts generated files for resolution of packages
                // in scripts in $HOME/.packagemanagement. See #3222
                || file.Contains(".packagemanagement")
            )
        )
        |> List.map IO.Path.GetDirectoryName
        |> List.distinct
        |> List.sortBy (fun f -> f.Length)
        |> function
            | [] -> failwith "Empty list passed to watcher"
            | [ dir ] -> dir
            | dir :: restDirs ->
                let rec getCommonDir (dir: string) =
                    // it's important to include a trailing separator when comparing, otherwise things
                    // like ["a/b"; "a/b.c"] won't get handled right
                    // https://github.com/fable-compiler/Fable/issues/2332
                    let dir' = withTrailingSep dir

                    if
                        restDirs
                        |> List.forall (fun d -> (withTrailingSep d).StartsWith(dir', StringComparison.Ordinal))
                    then
                        dir
                    else
                        match IO.Path.GetDirectoryName(dir) with // 'dir' is empty string ?
                        | null ->
                            let badPaths =
                                restDirs
                                |> List.filter (fun d ->
                                    not ((withTrailingSep d).StartsWith(dir', StringComparison.Ordinal))
                                )
                                |> List.truncate 20

                            [
                                "Fable is trying to find a common base directory for all files and projects referenced."
                                $"But '%s{dir'}' is not a common base directory for these source paths:"
                                for d in badPaths do
                                    $"    - {d}"
                                "If you think this is a bug, please run again with --verbose option and report."
                            ]
                            |> String.concat Environment.NewLine
                            |> failwith

                        | dir -> getCommonDir dir

                getCommonDir dir

open Util
open FileWatcher
open FileWatcherUtil

type FsWatcher() =
    let globFilters = [ "*.fs"; "*.fsi"; "*.fsx"; "*.fsproj"; "*.props"; "*.targets" ]

    let createWatcher () =
        let usePolling =
            // This is the same variable used by dotnet watch
            let envVar = Environment.GetEnvironmentVariable("DOTNET_USE_POLLING_FILE_WATCHER")

            not (isNull envVar)
            && (envVar.Equals("1", StringComparison.OrdinalIgnoreCase)
                || envVar.Equals("true", StringComparison.OrdinalIgnoreCase))

        let watcher: IFileSystemWatcher =
            if usePolling then
                Log.always ("Using polling watcher.")
                // Ignored for performance reasons:
                let ignoredDirectoryNameRegexes =
                    [ "(?i)node_modules"; "(?i)bin"; "(?i)obj"; "\..+" ]

                upcast new ResetablePollingFileWatcher(globFilters, ignoredDirectoryNameRegexes)
            else
                upcast new DotnetFileWatcher(globFilters)

        watcher

    let watcher = createWatcher ()

    let isNewSourceFile (path: string) =
        (path.EndsWith(".fs", StringComparison.Ordinal)
         || path.EndsWith(".fsi", StringComparison.Ordinal))
        && not (Naming.isInFableModules path)
        && not (path.Contains "/obj/")

    let mutable onChange: string option -> unit = ignore
    let mutable watchedFiles = HashSet<string>()
    let mutable watchesNewFiles = false
    let mutable basePath = ""

    do
        // It may happen we get the same path with different case in case-insensitive file systems
        // https://github.com/fable-compiler/Fable/issues/2277#issuecomment-737748220
        watcher.OnFileChange.Add(fun path ->
            let path = Path.normalizePath path

            match watchedFiles.TryGetValue path with
            | true, path -> onChange (Some path)
            | false, _ when watchesNewFiles && isNewSourceFile path -> onChange (Some path)
            | false, _ -> ()
        )

        watcher.OnError.Add(fun ev ->
            Log.verbose (lazy $"[WATCHER] {ev.GetException().Message}")
            onChange None
        )

    member _.BasePath = basePath

    member _.OnChange
        with set (value) = onChange <- value

    member _.Watch(files: string list, imports: string list, hasSourceGlobs: bool) =
        watchesNewFiles <- hasSourceGlobs
        watchedFiles <- HashSet(files @ imports, StringComparer.OrdinalIgnoreCase)
        // `Directory.Build.props` is often far above the project
        let newBasePath = getCommonBaseDir files

        // The events are lost until the watcher of the OS has started
        if newBasePath <> basePath then
            Log.verbose (lazy "Watcher started!")
            basePath <- newBasePath
            watcher.EnableRaisingEvents <- false
            watcher.BasePath <- newBasePath
            watcher.EnableRaisingEvents <- true

exception SourceFileReadError of file: string * error: exn

let private tagSourceReadErrors (sourceReader: string -> int * Lazy<string>) (file: string) =
    let tag (read: unit -> 'T) =
        try
            read ()
        with
        | :? IO.IOException
        | :? UnauthorizedAccessException as ex -> raise (SourceFileReadError(file, ex))

    let hash, source = tag (fun () -> sourceReader file)
    hash, lazy (tag (fun () -> source.Value))

type ProjectCracked(cliArgs: CliArgs, crackerResponse: CrackerResponse, sourceFiles: Fable.Compiler.File array) =

    let sourceReader =
        lazy
            (let sourceReader = snd (Fable.Compiler.File.MakeSourceReader sourceFiles)

             if cliArgs.IsWatch then
                 tagSourceReadErrors sourceReader
             else
                 sourceReader)

    // Shared by every file of the project: a warning can point at any file (inlined calls) and
    // files compile in parallel. A new ProjectCracked is built on every watch rebuild, so this
    // never outlives the source it was computed from.
    let warningSuppression =
        lazy
            (WarningSuppression.Resolver.FromCompilerOptions(
                crackerResponse.ProjectOptions.OtherOptions,
                sourceReader.Value
            ))

    member _.CliArgs = cliArgs
    member _.ProjectFile = cliArgs.ProjectFile
    member _.FableOptions = cliArgs.CompilerOptions
    member _.ProjectOptions = crackerResponse.ProjectOptions
    member _.References = crackerResponse.References
    member _.PrecompiledInfo = crackerResponse.PrecompiledInfo
    member _.CanReuseCompiledFiles = crackerResponse.CanReuseCompiledFiles
    member _.Packages = crackerResponse.Packages
    member _.DllReferences = crackerResponse.DllReferences
    member _.SourceFiles = sourceFiles

    member _.SourceFilePaths = sourceFiles |> Array.map (fun f -> f.NormalizedFullPath)

    member _.FableLibDir = crackerResponse.FableLibDir
    member _.FableModulesDir = crackerResponse.FableModulesDir
    member _.TreatmentWarningsAsErrors = crackerResponse.TreatWarningsAsErrors

    member _.MakeCompiler(currentFile, project, ?triggeredByDependency) =
        let opts =
            match triggeredByDependency with
            | Some t -> { cliArgs.CompilerOptions with TriggeredByDependency = t }
            | None -> cliArgs.CompilerOptions

        let fableLibDir = Path.getRelativePath currentFile crackerResponse.FableLibDir

        let watchDependencies, signatureDependencies =
            if cliArgs.IsWatch then
                Some(HashSet()), Some(HashSet())
            else
                None, None

        CompilerImpl(
            currentFile,
            project,
            opts,
            fableLibDir,
            crackerResponse.OutputType,
            ?outDir = cliArgs.OutDir,
            ?watchDependencies = watchDependencies,
            ?signatureDependencies = signatureDependencies,
            warningSuppression = warningSuppression.Value
        )

    /// Problems with the `fable-disable` directives themselves (typo'd codes, directives that
    /// suppress nothing). Only valid once every file has been compiled, since a directive in one
    /// file can be what suppresses a warning raised while compiling another.
    member _.DirectiveDiagnostics(files: string seq, ?onUnreadFile: string -> exn -> LogEntry) =
        files
        |> Seq.collect (fun file ->
            try
                warningSuppression.Value.GetDiagnostics([ file ])
                |> List.map (fun (file, d) ->
                    let pos: Position =
                        {
                            line = d.Line
                            column = 0
                        }

                    LogEntry.Make(
                        Severity.Warning,
                        d.Message,
                        fileName = file,
                        range = SourceLocation.Create(pos, pos, file),
                        code = d.Code
                    )
                )
            with
            | SourceFileReadError(_, ex)
            | (:? IO.IOException | :? UnauthorizedAccessException as ex) when Option.isSome onUnreadFile ->
                [ onUnreadFile.Value file ex ]
        )
        |> Array.ofSeq

    member _.IsSameProject(other: ProjectCracked) =
        let comparable (response: CrackerResponse) =
            { response with
                CanReuseCompiledFiles = false
                // Its assembly is one of the references
                PrecompiledInfo = None
                ProjectOptions = { response.ProjectOptions with LoadTime = DateTime.MinValue }
            }

        let isReferenceUpToDate (option: string) =
            not (option.StartsWith("-r:", StringComparison.Ordinal))
            || IO.File.GetLastWriteTimeUtc(option[3..]) < crackerResponse.ProjectOptions.LoadTime

        comparable crackerResponse = comparable other.CrackerResponse
        && crackerResponse.ProjectOptions.OtherOptions |> Array.forall isReferenceUpToDate

    member _.CrackerResponse = crackerResponse

    member _.MapSourceFiles(f) =
        ProjectCracked(cliArgs, crackerResponse, Array.map f sourceFiles)

    static member Init(cliArgs: CliArgs, ?evaluateOnly: bool) =
        let evaluateOnly = defaultArg evaluateOnly false
        Log.always $"Parsing {cliArgs.ProjectFileAsRelativePath}..."

        let result, ms =
            Performance.measure
            <| fun () ->
                let resolver: ProjectCrackerResolver = Compiler.MSBuildCrackerResolver()

                CrackerOptions(cliArgs, evaluateOnly) |> getFullProjectOpts resolver

        // We display "parsed" because "cracked" may not be understood by users
        Log.always
            $"Project and references ({result.ProjectOptions.SourceFiles.Length} source files) parsed in %i{ms}ms{Log.newLine}"

        Log.verbose (
            lazy
                $"""F# PROJECT: %s{cliArgs.ProjectFileAsRelativePath}
FABLE LIBRARY: {result.FableLibDir}
TARGET FRAMEWORK: {result.TargetFramework}
OUTPUT TYPE: {result.OutputType}

    %s{result.ProjectOptions.OtherOptions |> String.concat $"{Log.newLine}    "}
    %s{result.ProjectOptions.SourceFiles |> String.concat $"{Log.newLine}    "}{Log.newLine}"""
        )

        // If targeting Python, make sure users are not compiling the project as library by mistake
        // (imports won't work when running the code)
        match cliArgs.CompilerOptions.Language, result.OutputType with
        | Python, OutputType.Library ->
            Log.always
                "Compiling project as Library. If you intend to run the code directly, please set OutputType to Exe."
        | _ -> ()

        let sourceFiles = result.ProjectOptions.SourceFiles |> Array.map Fable.Compiler.File

        ProjectCracked(cliArgs, result, sourceFiles)

type FableCompileResult =
    Result<
        {|
            File: string
            OutPath: string
            HasOutput: bool
            Logs: LogEntry[]
            InlineExprs: (string * InlineExpr)[]
            WatchDependencies: string[]
            SignatureDependencies: string[]
        |},
        {|
            File: string
            Exception: exn
        |}
     >

let private (|SourceReadFailure|_|) (ex: exn) =
    let pick (ex: exn) =
        match ex with
        | SourceFileReadError(file, error) -> Some(file, error)
        | _ -> None

    match ex with
    // FCS can parse the files with Array.Parallel.map, which wraps the errors
    | :? AggregateException as ex ->
        let errors = ex.Flatten().InnerExceptions |> Seq.map pick |> Seq.toList

        if List.forall Option.isSome errors then
            List.tryHead errors |> Option.flatten
        else
            None
    | ex -> pick ex

type ReplyChannel = AsyncReplyChannel<Result< (* fsharpLogs *) LogEntry[] * FableCompileResult list, exn>>

type FableCompilerMsg =
    | GetFableProject of replyChannel: AsyncReplyChannel<Project>
    | StartCompilation of
        projCracked: ProjectCracked *
        filesToCompile: string[] *
        pathResolver: PathResolver *
        isSilent: bool *
        isTriggeredByDependency: (string -> bool) *
        getSignatureDependents: (string list * string list -> string[]) *
        ReplyChannel
    | FSharpFileTypeChecked of FSharpImplementationFileContents
    | FSharpCompilationFinished of FSharpCheckProjectResults
    | FableFileCompiled of string * FableCompileResult
    | UnexpectedError of exn

type FableCompilerState =
    {
        FableProj: Project
        PathResolver: PathResolver
        IsSilent: bool
        TriggeredByDependency: string -> bool
        ProjCracked: ProjectCracked
        GetSignatureDependents: string list * string list -> string[]
        /// Files whose public signature changed in this cycle, and the subset whose literal values changed
        SignatureChanges: string list
        LiteralChanges: string list
        FilesToCompile: string[]
        FilesToCompileSet: Set<string>
        FilesCompiledInCycle: Set<string>
        FilesCheckedButNotCompiled: Set<string>
        FableFilesToCompileExpectedCount: int
        FableFilesCompiledCount: int
        /// For Rust: the project's last file, held back until every other file
        /// has compiled. See the note where it is set.
        DelayedLastFile: string option
        FSharpLogs: LogEntry[]
        FableResults: FableCompileResult list
        HasFSharpCompilationFinished: bool
        ReplyChannel: ReplyChannel option
    }

    static member Create
        (
            fableProj,
            projCracked,
            filesToCompile: string[],
            ?pathResolver,
            ?isSilent,
            ?triggeredByDependency,
            ?getSignatureDependents,
            ?replyChannel
        )
        =
        {
            FableProj = fableProj
            PathResolver = defaultArg pathResolver PathResolver.Dummy
            IsSilent = defaultArg isSilent false
            TriggeredByDependency = defaultArg triggeredByDependency (fun _ -> false)
            ProjCracked = projCracked
            GetSignatureDependents = defaultArg getSignatureDependents (fun _ -> [||])
            SignatureChanges = []
            LiteralChanges = []
            FilesToCompile = filesToCompile
            FilesToCompileSet = set filesToCompile
            FilesCompiledInCycle = set filesToCompile
            FilesCheckedButNotCompiled = Set.empty
            FableFilesToCompileExpectedCount = filesToCompile |> Array.filter isImplementationFile |> Array.length
            FableFilesCompiledCount = 0
            DelayedLastFile = None
            FSharpLogs = [||]
            FableResults = []
            HasFSharpCompilationFinished = false
            ReplyChannel = replyChannel
        }

and FableCompiler(checker: InteractiveChecker, projCracked: ProjectCracked, fableProj: Project) =
    let activeReplyChannel: ReplyChannel option ref = ref None

    let agent =
        MailboxProcessor<FableCompilerMsg>.Start(fun agent ->
            let postTo toMsg work =
                async {
                    try
                        let! result = work ()
                        toMsg result |> agent.Post
                    with e ->
                        UnexpectedError e |> agent.Post
                }

            let startInThreadPool toMsg work = postTo toMsg work |> Async.Start

            let subscriber =
                if projCracked.CliArgs.NoParallelTypeCheck then
                    None
                else
                    Some(FSharpFileTypeChecked >> agent.Post)

            let typeCheck (sourceFiles: Fable.Compiler.File[]) (lastFile: string) =
                startInThreadPool
                    FSharpCompilationFinished
                    (fun () ->
                        let filePaths, sourceReader = Fable.Compiler.File.MakeSourceReader sourceFiles

                        let sourceReader =
                            if projCracked.CliArgs.IsWatch then
                                tagSourceReadErrors sourceReader
                            else
                                sourceReader

                        let filePaths, sourceReader = CodeServices.checkerFileNames filePaths sourceReader

                        checker.ParseAndCheckProject(
                            projCracked.ProjectFile,
                            filePaths,
                            sourceReader,
                            CodeServices.checkerFileName lastFile,
                            ?subscriber = subscriber
                        )
                    )

            let updateProject (state: FableCompilerState) (files: FSharpImplementationFileContents list) =
                let fableProj = state.FableProj.Update(files)

                let signatureChanges, literalChanges =
                    ((state.SignatureChanges, state.LiteralChanges), files)
                    ||> List.fold (fun (signatureChanges, literalChanges) file ->
                        let fileName = Path.normalizePathAndEnsureFsExtension file.FileName

                        match
                            Map.tryFind fileName state.FableProj.ImplementationFiles,
                            Map.tryFind fileName fableProj.ImplementationFiles
                        with
                        | Some before, Some after when FileSignature.Changed(before.Signature, after.Signature) ->
                            fileName :: signatureChanges,
                            (if FileSignature.LiteralsChanged(before.Signature, after.Signature) then
                                 fileName :: literalChanges
                             else
                                 literalChanges)
                        | _ -> signatureChanges, literalChanges
                    )

                { state with
                    FableProj = fableProj
                    SignatureChanges = signatureChanges
                    LiteralChanges = literalChanges
                }

            let fableCompile state fileName =
                let fableProj = state.FableProj

                startInThreadPool
                    FableFileCompiled
                    (fun () ->
                        async {
                            let com =
                                state.ProjCracked.MakeCompiler(
                                    fileName,
                                    fableProj,
                                    triggeredByDependency = state.TriggeredByDependency(fileName)
                                )

                            let! res = compileFile com projCracked.CliArgs state.PathResolver state.IsSilent

                            let res =
                                if not projCracked.CliArgs.Precompile then
                                    res
                                else
                                    res
                                    |> Result.map (fun res ->
                                        {| res with InlineExprs = fableProj.GetFileInlineExprs(com) |}
                                    )

                            return fileName, res
                        }
                    )

                { state with FilesCheckedButNotCompiled = Set.add fileName state.FilesCheckedButNotCompiled }

            let rec loop state =
                async {
                    match! agent.Receive() with
                    | UnexpectedError er ->
                        state.ReplyChannel |> Option.iter (fun ch -> Error er |> ch.Reply)

                        match er with
                        | SourceReadFailure _ -> return! loop state
                        | _ -> ()

                    | GetFableProject channel ->
                        channel.Reply(state.FableProj)
                        return! loop state

                    | StartCompilation(projCracked,
                                       filesToCompile,
                                       pathResolver,
                                       isSilent,
                                       isTriggeredByDependency,
                                       getSignatureDependents,
                                       replyChannel) ->
                        activeReplyChannel.Value <- Some replyChannel

                        let state =
                            FableCompilerState.Create(
                                state.FableProj,
                                projCracked,
                                filesToCompile,
                                pathResolver,
                                isSilent,
                                isTriggeredByDependency,
                                getSignatureDependents,
                                replyChannel
                            )

                        typeCheck projCracked.SourceFiles (Array.last filesToCompile)
                        return! loop state

                    | FSharpFileTypeChecked file ->
                        // It seems when there's a pair .fsi/.fs the F# compiler gives the .fsi extension to the implementation file
                        let fileName = file.FileName |> Path.normalizePath |> Path.ensureFsExtension

                        Log.verbose (
                            lazy $"Type checked: {IO.Path.GetRelativePath(projCracked.CliArgs.RootDir, file.FileName)}"
                        )

                        // Print F# AST to file
                        if projCracked.CliArgs.PrintAst then
                            let outPath = getOutPath projCracked.CliArgs state.PathResolver file.FileName
                            let outDir = IO.Path.GetDirectoryName(outPath)
                            Printers.printAst outDir [ file ]

                        let state =
                            if not (state.FilesToCompileSet.Contains(fileName)) then
                                state
                            else
                                let state = updateProject state [ file ]

                                // For Rust the last file has to compile after every other
                                // one: it re-exports the namespaces the other files
                                // register into a shared registry while they compile, so
                                // compiling it early silently drops whatever had not
                                // registered yet. It is held back here and released by
                                // FableFileCompiled once the rest are done -- a wait on
                                // the actual condition, where the fixed sleep this
                                // replaces only shrank the race for small projects.
                                if
                                    projCracked.CliArgs.CompilerOptions.Language = Rust
                                    && fileName = Array.last state.FilesToCompile
                                    && state.FableFilesCompiledCount < state.FableFilesToCompileExpectedCount - 1
                                then
                                    { state with
                                        DelayedLastFile = Some fileName
                                        // Marked pending so the finished check keeps
                                        // waiting for it.
                                        FilesCheckedButNotCompiled = Set.add fileName state.FilesCheckedButNotCompiled
                                    }
                                else
                                    fableCompile state fileName

                        return! loop state

                    | FSharpCompilationFinished results ->
                        Log.verbose (lazy "Type check finished")

                        let state =
                            { state with
                                FSharpLogs =
                                    Array.append
                                        state.FSharpLogs
                                        (CodeServices.getFSharpDiagnostics results.Diagnostics)
                                HasFSharpCompilationFinished = true
                            }

                        let state =
                            if projCracked.CliArgs.NoParallelTypeCheck then
                                let implFiles =
                                    if projCracked.CliArgs.CompilerOptions.OptimizeFSharpAst then
                                        results.GetOptimizedAssemblyContents().ImplementationFiles
                                    else
                                        results.AssemblyContents.ImplementationFiles

                                let state = updateProject state (List.ofSeq implFiles)

                                let filesToCompile =
                                    state.FilesToCompile
                                    |> Array.filter (fun file ->
                                        file.EndsWith(".fs", StringComparison.Ordinal)
                                        || file.EndsWith(".fsx", StringComparison.Ordinal)
                                    )

                                (state, filesToCompile) ||> Array.fold fableCompile
                            else
                                state

                        let dependents =
                            if List.isEmpty state.SignatureChanges then
                                [||]
                            else
                                state.GetSignatureDependents(state.SignatureChanges, state.LiteralChanges)
                                |> Array.filter (fun file -> not (state.FilesCompiledInCycle.Contains file))

                        if Array.isEmpty dependents then
                            FableCompiler.CheckIfCompilationIsFinished(state)
                            return! loop state
                        else
                            Log.verbose (
                                lazy
                                    $"""Signature changed in {String.concat ", " (state.SignatureChanges |> List.map File.relPathToCurDir)}, recompiling {dependents.Length} dependent files"""
                            )

                            let state =
                                { state with
                                    SignatureChanges = []
                                    LiteralChanges = []
                                    FilesToCompile = dependents
                                    FilesToCompileSet = set dependents
                                    FilesCompiledInCycle = Set.union state.FilesCompiledInCycle (set dependents)
                                    FableFilesToCompileExpectedCount =
                                        state.FableFilesToCompileExpectedCount
                                        + (dependents |> Array.filter isImplementationFile |> Array.length)
                                    HasFSharpCompilationFinished = false
                                }

                            typeCheck state.ProjCracked.SourceFiles (Array.last dependents)
                            return! loop state

                    | FableFileCompiled(fileName, result) ->
                        let state =
                            { state with
                                FableResults = result :: state.FableResults
                                FableFilesCompiledCount = state.FableFilesCompiledCount + 1
                                FilesCheckedButNotCompiled = Set.remove fileName state.FilesCheckedButNotCompiled
                            }

                        // Everything else is compiled: release the held-back Rust
                        // last file (see FSharpFileTypeChecked).
                        let state =
                            match state.DelayedLastFile with
                            | Some delayed when
                                state.FableFilesCompiledCount = state.FableFilesToCompileExpectedCount - 1
                                ->
                                fableCompile { state with DelayedLastFile = None } delayed
                            | _ -> state

                        if not state.IsSilent then
                            let msg =
                                let fileName = IO.Path.GetRelativePath(projCracked.CliArgs.RootDir, fileName)

                                $"Compiled {state.FableFilesCompiledCount}/{state.FableFilesToCompileExpectedCount}: {fileName}"

                            if projCracked.CliArgs.NoParallelTypeCheck then
                                Log.always msg
                            else
                                let isCi = String.IsNullOrEmpty(Environment.GetEnvironmentVariable("CI")) |> not

                                match projCracked.CliArgs.Verbosity with
                                | Verbosity.Silent -> ()
                                | Verbosity.Verbose -> Log.always msg
                                | Verbosity.Normal ->
                                    let hasRunProcess = Option.isSome projCracked.CliArgs.RunProcess

                                    // If a process has been registered to run after compilation
                                    // We don't want to rewrite the console output because it can cause
                                    // a deadlock if the spwaned process rewrite the console output at the same time
                                    // See https://github.com/fable-compiler/Fable/issues/3631
                                    if hasRunProcess then
                                        Log.always msg
                                    // Avoid log pollution in CI. Also, if output is redirected don't try to rewrite
                                    // the same line as it seems to cause problems, see #2727
                                    else if not isCi && not Console.IsOutputRedirected then
                                        let maxWidth = Console.WindowWidth - 3 // for the "..." when message is too long

                                        // If the message is longer than the terminal width it will jump to next line
                                        let msg =
                                            if msg.Length > maxWidth then
                                                msg.[..maxWidth] + "..."
                                            else
                                                msg

                                        let curCursorLeft = Console.CursorLeft

                                        Console.SetCursorPosition(0, Console.CursorTop)

                                        Console.Out.Write(msg)
                                        let diff = curCursorLeft - msg.Length

                                        if diff > 0 then
                                            Console.Out.Write(String.replicate diff " ")

                                            Console.SetCursorPosition(msg.Length, Console.CursorTop)

                        FableCompiler.CheckIfCompilationIsFinished(state)
                        return! loop state
                }

            FableCompilerState.Create(fableProj, projCracked, [||]) |> loop
        )

    do
        agent.Error.Add(fun e ->
            activeReplyChannel.Value
            |> Option.iter (fun channel -> Error e |> channel.Reply)
        )

    member _.GetFableProject() =
        agent.PostAndAsyncReply(GetFableProject)

    member _.StartCompilation
        (projCracked, filesToCompile, pathResolver, isSilent, isTriggeredByDependency, getSignatureDependents)
        =
        async {
            if Array.isEmpty filesToCompile then
                return [||], []
            else
                if not isSilent then
                    Log.always "Started Fable compilation..."

                let! results, ms =
                    Performance.measureAsync
                    <| fun () ->
                        agent.PostAndAsyncReply(fun channel ->
                            StartCompilation(
                                projCracked,
                                filesToCompile,
                                pathResolver,
                                isSilent,
                                isTriggeredByDependency,
                                getSignatureDependents,
                                channel
                            )
                        )

                return
                    match results with
                    | Ok results ->
                        Log.always $"{Log.newLine}Fable compilation finished in %i{ms}ms{Log.newLine}"

                        results
                    | Error(SourceReadFailure(file, ex)) -> raise (SourceFileReadError(file, ex))
                    | Error e -> e.Message + Log.newLine + e.StackTrace |> Fable.FableError |> raise
        }

    static member CheckIfCompilationIsFinished(state: FableCompilerState) =
        match state.HasFSharpCompilationFinished, Set.isEmpty state.FilesCheckedButNotCompiled, state.ReplyChannel with
        | true, true, Some channel ->
            // Fable results are not guaranteed to be in order but revert them to make them closer to the original order
            let fableResults = state.FableResults |> List.rev
            Ok(state.FSharpLogs, fableResults) |> channel.Reply
        | _ -> ()

    static member Init(projCracked: ProjectCracked) =
        async {
            let checker = InteractiveChecker.Create(projCracked.ProjectOptions)
            let! assemblies = checker.GetImportedAssemblies()

            let fableProj =
                Project.From(
                    projCracked.ProjectFile,
                    projCracked.ProjectOptions,
                    [],
                    assemblies,
                    Log.log,
                    ?precompiledInfo = (projCracked.PrecompiledInfo |> Option.map (fun i -> i :> _)),
                    getPlugin = Reflection.loadType projCracked.CliArgs
                )

            return FableCompiler(checker, projCracked, fableProj)
        }

    member _.CompileToFile(outFile: string) =
        let filePaths, sourceReader =
            Fable.Compiler.File.MakeSourceReader projCracked.SourceFiles

        let filePaths, sourceReader = CodeServices.checkerFileNames filePaths sourceReader

        checker.Compile(filePaths, sourceReader, outFile)

let private hasSourceGlobs (projectFile: string) =
    try
        XDocument.Load(projectFile).Descendants()
        |> Seq.filter (fun element -> element.Name.LocalName = "Compile")
        |> Seq.exists (fun element ->
            match element.Attribute(XName.Get "Include") with
            | null -> false
            | attribute -> attribute.Value.IndexOfAny [| '*'; '?' |] >= 0
        )
    with _ ->
        false

[<Struct>]
type FileVersion =
    {
        LastWriteTime: DateTime
        Length: int64
    }

    static member Missing =
        {
            LastWriteTime = DateTime.MinValue
            Length = 0L
        }

    static member Unknown =
        {
            LastWriteTime = DateTime.MaxValue
            Length = -1L
        }

    static member Get(path: string) =
        let file = IO.FileInfo(path)

        if file.Exists then
            {
                LastWriteTime = file.LastWriteTimeUtc
                Length = file.Length
            }
        else
            FileVersion.Missing

type Watcher =
    {
        Watcher: FsWatcher
        Delay: int
        ProjectFiles: Set<string>
        HasSourceGlobs: bool
        /// Taken before a cycle reads the file
        Versions: Map<string, FileVersion>
    }

    static member Create(watchDelay, projectFile) =
        {
            Watcher = FsWatcher()
            Delay = watchDelay
            ProjectFiles = Set.singleton projectFile
            HasSourceGlobs = false
            Versions = Map.empty
        }

    member this.TakeChanges(filesWithEvent: Set<string>) =
        let versions = this.Versions |> Map.map (fun path _ -> FileVersion.Get path)

        // An edit can keep the date and the size of a file
        let changes =
            versions
            |> Map.filter (fun path version -> version <> this.Versions[path] || filesWithEvent.Contains path)
            |> Map.keys
            |> HashSet

        if
            this.HasSourceGlobs
            && (Seq.exists (this.Versions.ContainsKey >> not) filesWithEvent
                || Seq.exists (IO.File.Exists >> not) changes)
        then
            changes.UnionWith this.ProjectFiles

        changes :> ISet<string>, { this with Versions = versions }

    member this.Watch(projCracked: ProjectCracked, parseStart: DateTime) =
        let projectFiles = projCracked.ProjectFile :: projCracked.References

        let sourceFiles =
            projCracked.SourceFilePaths
            |> Array.filter (Naming.isInFableModules >> not)
            |> Array.toList

        let files = projectFiles @ sourceFiles
        // A script is also a source file
        let projectFiles =
            projectFiles
            |> List.filter (fun file -> file.EndsWith(".fsproj", StringComparison.Ordinal))

        // MSBuild looks for these files in every folder above the project
        let implicitImports =
            projectFiles
            |> List.collect (
                IO.Path.GetDirectoryName
                >> List.unfold (fun dir ->
                    if String.IsNullOrEmpty dir then
                        None
                    else
                        Some(dir, IO.Path.GetDirectoryName dir)
                )
            )
            |> List.distinct
            |> List.collect (fun dir ->
                [
                    "Directory.Build.props"
                    "Directory.Build.targets"
                    "Directory.Packages.props"
                ]
                |> List.map (fun name -> IO.Path.Combine(dir, name))
            )

        let imports =
            projectFiles
            |> List.collect getProjectImports
            |> List.append implicitImports
            |> List.map Path.normalizePath
            |> List.distinct
            // The parse itself can write these files
            |> List.filter (fun file -> not (file.Contains "/obj/"))

        let hasSourceGlobs = projectFiles @ imports |> List.exists hasSourceGlobs
        this.Watcher.Watch(files, imports, hasSourceGlobs)
        let projectFiles = set (projectFiles @ imports)

        let getVersion path =
            match Map.tryFind path this.Versions with
            | Some version -> version
            | None ->
                let version = FileVersion.Get path

                // The parse has perhaps read the previous version
                if projectFiles.Contains path && version.LastWriteTime >= parseStart then
                    FileVersion.Unknown
                else
                    version

        { this with
            ProjectFiles = projectFiles
            HasSourceGlobs = hasSourceGlobs
            Versions = files @ imports |> List.map (fun path -> path, getVersion path) |> Map
        }

type State =
    {
        CliArgs: CliArgs
        ProjectCrackedAndFableCompiler: (ProjectCracked * FableCompiler) option
        WatchDependencies: Map<string, string[]>
        SignatureDependencies: Map<string, string[]>
        PendingFiles: string[]
        ProjectError: string option
        DeduplicateDic: ConcurrentDictionary<string, string>
        Watcher: Watcher option
        SilentCompilation: bool
        RecompileAllFiles: bool
    }

    member this.TriggeredByDependency(path: string, changes: ISet<string>) =
        match Map.tryFind path this.WatchDependencies with
        | None -> false
        | Some watchDependencies -> watchDependencies |> Array.exists changes.Contains

    member this.GetPathResolver(?precompiledInfo: PrecompiledInfoImpl) =
        { new PathResolver with
            member _.TryPrecompiledOutPath(sourceDir, relativePath) =
                match precompiledInfo with
                | None -> None
                | Some precompiledInfo ->
                    let fullPath = IO.Path.Combine(sourceDir, relativePath) |> Path.normalizeFullPath

                    precompiledInfo.TryPrecompiledOutPath(fullPath)

            member _.GetOrAddDeduplicateTargetDir(importDir: string, addTargetDir) =
                // importDir must be trimmed and normalized by now, but lower it just in case
                // as some OS use case insensitive paths
                let importDir = importDir.ToLower()

                lock
                    this.DeduplicateDic
                    (fun () ->
                        match this.DeduplicateDic.TryGetValue(importDir) with
                        | true, targetDir -> targetDir
                        | false, _ ->
                            let targetDir = set this.DeduplicateDic.Values |> addTargetDir
                            this.DeduplicateDic[importDir] <- targetDir
                            targetDir
                    )
        }

    static member Create(cliArgs, ?watchDelay, ?recompileAllFiles) =
        {
            CliArgs = cliArgs
            ProjectCrackedAndFableCompiler = None
            WatchDependencies = Map.empty
            SignatureDependencies = Map.empty
            Watcher =
                watchDelay
                |> Option.map (fun delay -> Watcher.Create(delay, cliArgs.ProjectFile))
            DeduplicateDic = ConcurrentDictionary()
            PendingFiles = [||]
            ProjectError = None
            SilentCompilation = false
            RecompileAllFiles = defaultArg recompileAllFiles false
        }

let private getFilesToCompile (state: State) (changes: ISet<string>) (projCracked: ProjectCracked) =
    let pendingFiles = set state.PendingFiles

    // Clear the hash of files that have changed
    let projCracked =
        projCracked.MapSourceFiles(fun file ->
            if changes.Contains(file.NormalizedFullPath) then
                Fable.Compiler.File(file.NormalizedFullPath)
            else
                file
        )

    let pathResolver = state.GetPathResolver()

    let filesToCompile =
        projCracked.SourceFilePaths
        |> Array.filter (fun path ->
            changes.Contains path
            || pendingFiles.Contains path
            || state.TriggeredByDependency(path, changes)
            || (
                // If files have been deleted, we should likely recompile after first deletion
                let outPath = getOutPath state.CliArgs pathResolver path

                let wasDeleted =
                    (path.EndsWith(".fs") || path.EndsWith(".fsx")) && not (IO.File.Exists outPath)

                wasDeleted)
        )

    Log.verbose (lazy $"""Files to compile:{Log.newLine}    {filesToCompile |> String.concat $"{Log.newLine}    "}""")

    projCracked, filesToCompile

let private emptyOutputsPath (projCracked: ProjectCracked) =
    IO.Path.Combine(projCracked.FableModulesDir, "empty_outputs.json")

let private readEmptyOutputs projCracked =
    try
        Json.read<Map<string, FileVersion>>(emptyOutputsPath projCracked)
    with _ ->
        Map.empty

let private writeEmptyOutputs projCracked parseStart (results: FableCompileResult list) =
    let path = emptyOutputsPath projCracked
    let tempPath = path + "." + IO.Path.GetRandomFileName()

    try
        try
            // The watch path still selects sources with missing outputs, so a successful
            // cycle refreshes the record for sources whose output is absent.
            let emptyOutputs =
                results
                |> List.choose (
                    function
                    | Ok res when not res.HasOutput ->
                        let version = FileVersion.Get res.File

                        if version <> FileVersion.Missing && version.LastWriteTime < parseStart then
                            Some(res.File, version)
                        else
                            None
                    | _ -> None
                )
                |> Map.ofList

            Json.write tempPath emptyOutputs
            IO.File.Move(tempPath, path, true)
            true
        with er ->
            Log.verbose (lazy $"Cannot update {File.relPathToCurDir path}: {er.Message}")
            false
    finally
        File.safeDelete tempPath

let private areCompiledFilesUpToDate (state: State) (projCracked: ProjectCracked) (filesToCompile: string[]) =
    try
        let mutable foundCompiledFile = false
        let pathResolver = state.GetPathResolver()
        let emptyOutputs = lazy (readEmptyOutputs projCracked)

        let upToDate =
            filesToCompile
            |> Array.filter (fun file ->
                file.EndsWith(".fs", StringComparison.Ordinal)
                || file.EndsWith(".fsx", StringComparison.Ordinal)
            )
            |> Array.forall (fun source ->
                let outPath = getOutPath state.CliArgs pathResolver source

                if IO.File.Exists(outPath) then
                    foundCompiledFile <- true

                    let upToDate = IO.File.GetLastWriteTime(source) < IO.File.GetLastWriteTime(outPath)

                    if not upToDate then
                        Log.verbose (
                            lazy
                                $"Output file {File.relPathToCurDir outPath} is older than {File.relPathToCurDir source}"
                        )

                    upToDate
                else
                    let upToDate =
                        Map.tryFind source emptyOutputs.Value
                        |> Option.exists (fun version -> FileVersion.Get source = version)

                    if not upToDate then
                        Log.verbose (lazy $"Output file {File.relPathToCurDir outPath} is missing")

                    upToDate
            )
        // If we don't find compiled files, assume we need recompilation
        upToDate && foundCompiledFile
    with er ->
        Log.warning ("Cannot check timestamp of compiled files: " + er.Message)
        false

let private unfinishedCompilationMarker (projCracked: ProjectCracked) =
    IO.Path.Combine(projCracked.FableModulesDir, "compilation_unfinished")

let private setUnfinishedCompilation (projCracked: ProjectCracked) (isUnfinished: bool) =
    let marker = unfinishedCompilationMarker projCracked

    try
        if isUnfinished then
            IO.File.WriteAllText(marker, "")
        else
            IO.File.Delete(marker)
    with er ->
        Log.verbose (lazy $"Cannot update {File.relPathToCurDir marker}: {er.Message}")

let private canSkipCompilation (state: State) (projCracked: ProjectCracked) (filesToCompile: string[]) =
    projCracked.CanReuseCompiledFiles
    && not (IO.File.Exists(unfinishedCompilationMarker projCracked))
    && areCompiledFilesUpToDate state projCracked filesToCompile
    && (not state.CliArgs.Precompile
        || (IO.File.Exists(PrecompiledInfoImpl.GetDllPath projCracked.FableModulesDir)
            && IO.File.Exists(PrecompiledInfoImpl.GetPath projCracked.FableModulesDir)))

// Library .erl files now live in src/ subdirectories (rebar3 convention).
let private erlLibSrcRelDir =
    IO.Path.Combine("fable_modules", "fable-library-beam", "src")

let private compileBeamFiles (workingDir: string) =
    let erlLibSrcDir = IO.Path.Combine(workingDir, erlLibSrcRelDir)

    // Compile fable-library-beam .erl files if any .beam files are missing
    if IO.Directory.Exists(erlLibSrcDir) then
        let erlFiles = IO.Directory.GetFiles(erlLibSrcDir, "*.erl")

        let needsCompile =
            erlFiles
            |> Array.exists (fun f -> not (IO.File.Exists(IO.Path.ChangeExtension(f, ".beam"))))

        if needsCompile then
            let erlFileNames = erlFiles |> Array.map IO.Path.GetFileName |> Array.toList

            Process.runSyncWithEnv
                []
                erlLibSrcDir
                "erlc"
                ("+nowarn_ignored" :: "+nowarn_failed" :: "+nowarn_shadow_vars" :: erlFileNames)
            |> ignore

    // Compile all .erl files in src/ (project output files go there now)
    let mainSrcDir = IO.Path.Combine(workingDir, "src")

    let mainErlFiles =
        if IO.Directory.Exists(mainSrcDir) then
            IO.Directory.GetFiles(mainSrcDir, "*.erl")
            |> Array.map IO.Path.GetFileName
            |> Array.toList
        else
            []

    if not mainErlFiles.IsEmpty then
        // -pa path is relative to the directory erlc is invoked from (mainSrcDir)
        let relLibPath = IO.Path.Combine("..", "fable_modules", "fable-library-beam", "src")

        Process.runSyncWithEnv
            []
            mainSrcDir
            "erlc"
            ("+nowarn_ignored"
             :: "+nowarn_failed"
             :: "+nowarn_shadow_vars"
             :: "-pa"
             :: relLibPath
             :: mainErlFiles)
        |> ignore

/// Erlang's module namespace is flat and global, and an .erl file must be named after the module
/// it declares. Two source files that map to the same module name therefore write the same output
/// file, and whichever is compiled last silently overwrites the other — its functions simply
/// disappear from the output. A module named after one of OTP's own is just as fatal: the two
/// names are the same atom, and whichever module loses the lookup is unreachable. Both failures
/// surface only as `undef` at runtime, so fail here instead, while we can still say which files
/// are to blame.
let private checkBeamModuleNames (cliArgs: CliArgs) (sourceFiles: string seq) =
    let modules =
        sourceFiles
        |> Seq.filter Fable.Beam.Naming.isGeneratedModuleSource
        |> Seq.map (fun path -> Pipeline.Beam.moduleName cliArgs path, path)
        |> Seq.toArray

    let fail (message: string) (details: string seq) =
        let details = details |> String.concat Log.newLine
        Fable.FableError($"{message}{Log.newLine}{details}") |> raise

    let duplicates =
        modules
        |> Array.groupBy fst
        |> Array.choose (fun (moduleName, files) ->
            if files.Length > 1 then
                let paths =
                    files
                    |> Array.map (fun (_, path) -> "  " + File.relPathToCurDir path)
                    |> String.concat Log.newLine

                Some $"'{moduleName}' is generated from more than one file:{Log.newLine}{paths}"
            else
                None
        )

    if not (Array.isEmpty duplicates) then
        fail
            ("Erlang module names must be unique across the whole compilation: the module namespace "
             + "is global and each module is written to a file named after it, so one of these would "
             + "silently overwrite the other. Rename one of the files, or move it to a different "
             + "assembly.")
            duplicates

    let shadowed =
        modules
        |> Array.filter (fst >> Fable.Beam.Naming.otpModules.Contains)
        |> Array.map (fun (moduleName, path) -> $"  '{moduleName}' from {File.relPathToCurDir path}")

    if not (Array.isEmpty shadowed) then
        fail
            ("These files generate Erlang modules that shadow OTP's own: the module namespace is "
             + "global, so the generated module and OTP's would be the same atom and one of them "
             + "unreachable. Rename the file, or move it to a directory or assembly whose name does "
             + "not produce a clashing module name.")
            shadowed

let private generateBeamScaffold (cliArgs: CliArgs) (entryModule: string) =
    let outDir =
        cliArgs.OutDir
        |> Option.defaultWith (fun () -> IO.Path.GetDirectoryName cliArgs.ProjectFile)

    let projectName =
        IO.Path.GetFileNameWithoutExtension(cliArgs.ProjectFile)
        |> Pipeline.Beam.normalizeAppName

    let generatedMarker = "%% Generated by Fable - safe to regenerate"
    let fableModulesDir = IO.Path.Combine(outDir, "fable_modules")

    let isFableGenerated (path: string) =
        if IO.File.Exists(path) then
            use reader = new IO.StreamReader(path)
            let firstLine = reader.ReadLine()

            firstLine <> null
            && firstLine.StartsWith(generatedMarker, StringComparison.Ordinal)
        else
            false

    let writeIfChanged (path: string) (content: string) =
        if not (IO.File.Exists(path)) || IO.File.ReadAllText(path) <> content then
            IO.File.WriteAllText(path, content)

    let appContent (appName: string) (version: string) =
        $"""{generatedMarker}
{{application, {appName}, [
  {{description, "Fable compiled application"}},
  {{vsn, "{version}"}},
  {{modules, []}},
  {{registered, []}},
  {{applications, [kernel, stdlib]}}
]}}.
"""

    let depRebarConfig () =
        $"""{generatedMarker}
{{erl_opts, [debug_info]}}.
"""

    // Discover fable_modules dep directories
    let deps =
        if IO.Directory.Exists(fableModulesDir) then
            IO.Directory.GetDirectories(fableModulesDir)
            |> Array.map (fun dir ->
                let dirName = IO.Path.GetFileName(dir)
                dirName, Pipeline.Beam.deriveDepAppName dirName, Pipeline.Beam.extractDepVersion dirName
            )
            |> Array.toList
        else
            []

    // Write src/<project>.app.src
    let srcDir = IO.Path.Combine(outDir, "src")
    IO.Directory.CreateDirectory(srcDir) |> ignore
    writeIfChanged (IO.Path.Combine(srcDir, projectName + ".app.src")) (appContent projectName "0.1.0")

    // Module names are qualified by the app they belong to, so the entry point of a project
    // compiled from Program.fs is `my_app_program:main/0`, not `main:main/0`. Emit a `main`
    // shim forwarding to it so runners have a stable, well-known entry module to call.
    //
    // Not for fable-library: its compiled output is copied into every consuming app's
    // fable_modules, so a `main` module of its own would collide with the app's.
    if
        entryModule <> "main"
        && not (Fable.Beam.Naming.isFableLibraryPath cliArgs.ProjectFile)
        && IO.File.Exists(IO.Path.Combine(srcDir, entryModule + ".erl"))
    then
        // An F# `[<EntryPoint>]` is `string[] -> int`, so it lowers to `main/1`, takes the argv, and
        // returns the process exit code. A project without one (top-level effects only) has no
        // `main/1` to call, so fall back to `main/0` when that is what the entry module exports.
        //
        // The argv has to cross into Fable's representations on the way in: an F# array is a
        // reference read with `erlang:get/1`, and an F# string is a UTF-8 binary — whereas a runner
        // hands us a plain list of char lists. Passing that list straight through would reach
        // `erlang:get(Argv)` inside the entry module, yield `undefined`, and fail with `badarg`.
        //
        // And the exit code has to cross back out: an `[<EntryPoint>]` returning non-zero must exit
        // non-zero, or a failing test suite reports success. `halt/1` flushes stdout by default, so
        // the program's output is not lost. A `main/0` entry has no exit code to propagate, and
        // returns normally so the runner's `-s init stop` ends the VM as before.
        let mainShim =
            $"""{generatedMarker}
-module(main).
-export([main/0, main/1]).

main() -> main([]).

main(Args) ->
    ok = setup_io(),
    _ = code:ensure_loaded({entryModule}),
    case erlang:function_exported({entryModule}, main, 1) of
        true ->
            Argv = fable_utils:new_ref([unicode:characters_to_binary(A) || A <- Args]),
            exit_with({entryModule}:main(Argv));
        false ->
            {entryModule}:main()
    end.

%% An F# string is a UTF-8 binary, and every path that prints one — `Console.WriteLine`, `printfn` —
%% writes it with the `~ts` (unicode) modifier. That only reaches the terminal intact on a device
%% whose encoding is unicode; on the latin1 default of `erl -noshell` a non-latin1 codepoint comes
%% out as a `\\x{{2713}}` escape. The `+pc unicode` VM flag does not do this — it only affects
%% printable-list detection in `~p`.
setup_io() ->
    _ = io:setopts(standard_io, [{{encoding, unicode}}]),
    _ = io:setopts(standard_error, [{{encoding, unicode}}]),
    ok.

exit_with(Code) when is_integer(Code) -> erlang:halt(Code);
exit_with(_) -> ok.
"""

        writeIfChanged (IO.Path.Combine(srcDir, "main.erl")) mainShim

    // Write root rebar.config
    let rootRebarConfig = IO.Path.Combine(outDir, "rebar.config")

    let rootRebarConfigContent () =
        $"""{generatedMarker}
{{erl_opts, [debug_info]}}.

{{project_app_dirs, [".", "fable_modules/*"]}}.
"""

    if not (IO.File.Exists(rootRebarConfig)) then
        IO.File.WriteAllText(rootRebarConfig, rootRebarConfigContent ())
        Log.always $"[BEAM] Generated rebar.config"
    elif isFableGenerated rootRebarConfig then
        let newContent = rootRebarConfigContent ()

        if IO.File.ReadAllText(rootRebarConfig) <> newContent then
            IO.File.WriteAllText(rootRebarConfig, newContent)
            Log.always "[BEAM] Updated rebar.config"
    else
        Log.warning
            "[BEAM] rebar.config exists and was not generated by Fable — skipping update. \
             Delete it to let Fable regenerate it."

    // Write per-dep src/<app>.app.src and rebar.config
    for (dirName, appName, version) in deps do
        let depDir = IO.Path.Combine(fableModulesDir, dirName)
        let depSrcDir = IO.Path.Combine(depDir, "src")
        IO.Directory.CreateDirectory(depSrcDir) |> ignore

        // src/<app>.app.src — always regenerated; rebar3 uses this when building the dep as a project app
        writeIfChanged (IO.Path.Combine(depSrcDir, appName + ".app.src")) (appContent appName version)

        // dep rebar.config — regenerated when absent or Fable-generated
        let depRebarConfigPath = IO.Path.Combine(depDir, "rebar.config")

        if not (IO.File.Exists(depRebarConfigPath)) || isFableGenerated depRebarConfigPath then
            writeIfChanged depRebarConfigPath (depRebarConfig ())

let private runProcessAndForget (cliArgs: CliArgs) (runProc: RunProcess) =
    let workingDir = cliArgs.RootDir

    let exeFile =
        File.tryNodeModulesBin workingDir runProc.ExeFile
        |> Option.defaultValue runProc.ExeFile

    Process.startWithEnv cliArgs.RunProcessEnv workingDir exeFile runProc.Args
    { cliArgs with RunProcess = None }

let private checkRunProcess (state: State) (projCracked: ProjectCracked) (compilationExitCode: int) =
    let cliArgs = state.CliArgs

    match cliArgs.RunProcess with
    // Only run process if there are no errors
    | _ when compilationExitCode <> 0 -> compilationExitCode, state
    | None -> 0, state
    | Some runProc ->
        let workingDir = cliArgs.RootDir

        let findLastFileFullPath () =
            let pathResolver = state.GetPathResolver()
            let lastFile = Array.last projCracked.SourceFiles
            getOutPath cliArgs pathResolver lastFile.NormalizedFullPath

        // Fable's getRelativePath version ensures there's always a period in front of the path: ./
        let findLastFileRelativePath () =
            findLastFileFullPath () |> Path.getRelativeFileOrDirPath true workingDir false

        let exeFile, args =
            match cliArgs.CompilerOptions.Language, runProc.ExeFile with
            | Python, Naming.placeholder ->
                let lastFilePath = findLastFileRelativePath ()
                "python", lastFilePath :: runProc.Args
            | Rust, Naming.placeholder ->
                let lastFileDir = IO.Path.GetDirectoryName(findLastFileFullPath ())

                let args =
                    match File.tryFindUpwards "Cargo.toml" lastFileDir with
                    | Some path -> "--manifest-path" :: path :: runProc.Args
                    | None -> runProc.Args

                "cargo", "run" :: args
            | Dart, Naming.placeholder ->
                let lastFilePath = findLastFileRelativePath ()
                "dart", "run" :: lastFilePath :: runProc.Args
            | JavaScript, Naming.placeholder ->
                let lastFilePath = findLastFileRelativePath ()
                "node", lastFilePath :: runProc.Args
            | Beam, Naming.placeholder ->
                let moduleName = IO.Path.GetFileNameWithoutExtension(findLastFileFullPath ())
                compileBeamFiles workingDir

                "erl",
                [
                    "-noshell"
                    "-pa"
                    "src" // project .beam files are compiled into src/
                    "-pa"
                    erlLibSrcRelDir // library .beam files are in fable_modules/.../src/
                    "-eval"
                    $"{moduleName}:main()"
                    "-s"
                    "init"
                    "stop"
                ]
                @ runProc.Args
            | (JavaScript | TypeScript), exeFile ->
                File.tryNodeModulesBin workingDir exeFile |> Option.defaultValue exeFile, runProc.Args
            | _, exeFile -> exeFile, runProc.Args

        if Option.isSome state.Watcher then
            Process.startWithEnv cliArgs.RunProcessEnv workingDir exeFile args

            let runProc =
                if runProc.IsWatch then
                    Some runProc
                else
                    None

            0, { state with CliArgs = { cliArgs with RunProcess = runProc } }
        else
            // TODO: When not in watch mode, run process out of this scope to free memory used by Fable/F# compiler
            let exitCode = Process.runSyncWithEnv cliArgs.RunProcessEnv workingDir exeFile args

            exitCode, state

let private checkModuleNames (projCracked: ProjectCracked) =
    if projCracked.CliArgs.CompilerOptions.Language = Beam then
        checkBeamModuleNames projCracked.CliArgs projCracked.SourceFilePaths

let private compilationCycle (state: State) (changes: ISet<string>) =
    async {
        let cliArgs = state.CliArgs
        let parseStart = DateTime.UtcNow

        let watch projCracked (state: State) =
            { state with Watcher = state.Watcher |> Option.map (fun w -> w.Watch(projCracked, parseStart)) }

        let state, projCracked, fableCompiler, filesToCompile =
            let start (projCracked: ProjectCracked) =
                { state with
                    WatchDependencies = Map.empty
                    SignatureDependencies = Map.empty
                    PendingFiles = [||]
                    ProjectError = None
                    DeduplicateDic = ConcurrentDictionary()
                }
                |> watch projCracked,
                projCracked,
                None,
                projCracked.SourceFilePaths

            match state.ProjectCrackedAndFableCompiler with
            | None ->
                // #if DEBUG
                // let evaluateOnly = true
                // #else
                let evaluateOnly = false
                // #endif
                ProjectCracked.Init(cliArgs, evaluateOnly) |> start

            | Some(projCracked, fableCompiler) ->
                let projectChanged =
                    match state.Watcher with
                    | Some watcher -> changes.Overlaps watcher.ProjectFiles
                    | None -> false

                let parsed =
                    if projectChanged then
                        try
                            let projCracked =
                                ProjectCracked.Init({ cliArgs with NoCache = true }, evaluateOnly = true)

                            checkModuleNames projCracked
                            Some(Ok projCracked)
                        with
                        | Fable.FableError message -> Some(Error message)
                        | e ->
                            Log.verbose (lazy e.StackTrace)
                            Some(Error e.Message)
                    else
                        None

                match parsed with
                | Some(Ok newProjCracked) when not (projCracked.IsSameProject newProjCracked) -> start newProjCracked
                | _ ->
                    let state =
                        match parsed with
                        // The imported files can change without another effect
                        | Some(Ok _) -> { state with ProjectError = None } |> watch projCracked
                        | Some(Error error) -> { state with ProjectError = Some error }
                        | None -> state

                    let changes =
                        if state.RecompileAllFiles then
                            HashSet projCracked.SourceFilePaths :> ISet<_>
                        else
                            changes

                    let projCracked, filesToCompile = getFilesToCompile state changes projCracked

                    state, projCracked, Some fableCompiler, filesToCompile

        // If not in watch mode and projCracked.CanReuseCompiledFiles, skip compilation if compiled files are up-to-date
        // NOTE: Don't skip Fable compilation in watch mode because we need to calculate watch dependencies
        if
            Option.isNone state.Watcher
            && canSkipCompilation state projCracked filesToCompile
        then
            Log.always "Skipped compilation because all generated files are up-to-date!"

            let exitCode, state = checkRunProcess state projCracked 0

            return
                {|
                    State = state
                    ErrorLogs = [||]
                    OtherLogs = [||]
                    ExitCode = exitCode
                    SourceReadFailed = false
                |}
        else
            // Optimization for watch mode, if files haven't changed run the process as with --runFast
            let state, cliArgs =
                match cliArgs.RunProcess with
                | Some runProc when
                    Option.isSome state.Watcher
                    && not runProc.IsWatch
                    && runProc.ExeFile <> Naming.placeholder
                    && canSkipCompilation state projCracked filesToCompile
                    ->
                    let cliArgs = runProcessAndForget cliArgs runProc

                    { state with
                        CliArgs = cliArgs
                        SilentCompilation = true
                    },
                    cliArgs
                | _ -> state, cliArgs

            checkModuleNames projCracked

            let! fableCompiler =
                match fableCompiler with
                | None -> FableCompiler.Init(projCracked)
                | Some fableCompiler -> async.Return fableCompiler

            // Literal values are inlined by the F# compiler, so a changed literal file is followed by every later file
            let getSignatureDependents (changedFiles: string list, literalFiles: string list) =
                let changedFiles = set changedFiles

                let firstLiteralFile =
                    literalFiles
                    |> List.choose (fun file -> Array.tryFindIndex ((=) file) projCracked.SourceFilePaths)
                    |> List.sort
                    |> List.tryHead

                projCracked.SourceFilePaths
                |> Array.indexed
                |> Array.filter (fun (index, path) ->
                    (match Map.tryFind path state.SignatureDependencies with
                     | Some dependencies -> dependencies |> Array.exists changedFiles.Contains
                     | None -> false)
                    || (
                        match firstLiteralFile with
                        | Some literalIndex -> index > literalIndex
                        | None -> false
                    )
                )
                |> Array.map snd

            setUnfinishedCompilation projCracked true

            let unreadFileLog (file: string) (ex: exn) =
                LogEntry.MakeError($"Fable will try again to read this file: {ex.Message}", fileName = file)

            let! sourceReadFailed, (fsharpLogs, fableResults) =
                async {
                    try
                        let! results =
                            fableCompiler.StartCompilation(
                                projCracked, // Make sure to pass the up-to-date source files (with cleared hashes for changed files)
                                filesToCompile,
                                state.GetPathResolver(?precompiledInfo = projCracked.PrecompiledInfo),
                                state.SilentCompilation,
                                (fun f -> state.TriggeredByDependency(f, changes)),
                                getSignatureDependents
                            )

                        return false, results
                    with SourceFileReadError(file, ex) ->
                        if Option.isSome state.Watcher then
                            return true, ([| unreadFileLog file ex |], [])
                        else
                            return ex.Message + Log.newLine + ex.StackTrace |> Fable.FableError |> raise
                }

            let logs, watchDependencies, signatureDependencies =
                ((fsharpLogs, state.WatchDependencies, state.SignatureDependencies), fableResults)
                ||> List.fold (fun (logs, deps, sigDeps) ->
                    function
                    | Ok res ->
                        let logs = Array.append logs res.Logs
                        let deps = Map.add res.File res.WatchDependencies deps
                        let sigDeps = Map.add res.File res.SignatureDependencies sigDeps
                        logs, deps, sigDeps
                    | Error e ->
                        let log =
                            match e.Exception with
                            | Fable.FableError msg -> LogEntry.MakeError(msg, fileName = e.File)
                            | SourceReadFailure(file, ex) when Option.isSome state.Watcher -> unreadFileLog file ex
                            | SourceReadFailure(_, ex)
                            | ex ->
                                let msg = ex.Message + Log.newLine + ex.StackTrace

                                LogEntry.MakeError(msg, fileName = e.File, tag = "EXCEPTION")

                        Array.append logs [| log |], deps, sigDeps
                )

            let sourceReadFailed =
                sourceReadFailed
                || (Option.isSome state.Watcher
                    && fableResults
                       |> List.exists (
                           function
                           | Error e ->
                               match e.Exception with
                               | SourceReadFailure _ -> true
                               | _ -> false
                           | Ok _ -> false
                       ))

            // The files that depend on a changed signature are only known after the compilation
            let filesToCompile =
                fableResults
                |> List.map (
                    function
                    | Ok res -> res.File
                    | Error e -> e.File
                )
                |> Seq.append filesToCompile
                |> set

            // Every file is compiled by now, so a directive that still hasn't suppressed anything
            // really is unused - checking earlier would flag directives that only ever fire for a
            // warning raised while some later file was being compiled.
            let logs, sourceReadFailed =
                if sourceReadFailed then
                    logs, true
                elif Option.isSome state.Watcher then
                    let unread = ref false

                    let directiveLogs =
                        projCracked.DirectiveDiagnostics(
                            filesToCompile,
                            fun file ex ->
                                unread.Value <- true
                                unreadFileLog file ex
                        )

                    Array.append logs directiveLogs, unread.Value
                else
                    Array.append logs (projCracked.DirectiveDiagnostics filesToCompile), false

            let logs =
                match state.ProjectError with
                | Some error -> Array.append logs [| LogEntry.MakeError(error, fileName = projCracked.ProjectFile) |]
                | None -> logs

            let state =
                { state with
                    PendingFiles = [||]
                    WatchDependencies = watchDependencies
                    SignatureDependencies = signatureDependencies
                    SilentCompilation = false
                }

            let errorLogs, otherLogs =
                // Sometimes errors are duplicated
                logs
                |> Array.distinct
                // Ignore warnings from packages in `fable_modules` folder
                |> Array.filter (fun log ->
                    match log.Severity with
                    // We deal with errors later
                    | Severity.Error -> true
                    | Severity.Info
                    | Severity.Warning ->
                        match log.FileName with
                        | Some filename when
                            Naming.isInFableModules (filename) || not (filesToCompile.Contains(filename))
                            ->
                            false
                        | _ -> true
                )
                // We can't forward TreatWarningsAsErrors to FCS because it would generate errors
                // in packages code (Fable recreate a single project with all packages source files)
                // For this reason, we need to handle the conversion ourselves here
                // It applies to all logs (Fable, F#, etc.)
                |> fun logs ->
                    if projCracked.TreatmentWarningsAsErrors then
                        logs
                        |> Array.map (fun log ->
                            match log.Severity with
                            | Severity.Warning -> { log with Severity = Severity.Error }
                            | _ -> log
                        )
                    else
                        logs
                |> Array.partition (fun log -> log.Severity = Severity.Error)

            otherLogs
            |> Array.iter (fun log ->
                match log.Severity with
                | Severity.Error -> () // In theory, we shouldn't have errors here
                | Severity.Info -> formatLog cliArgs.RootDir log |> Log.always
                | Severity.Warning -> formatLog cliArgs.RootDir log |> Log.warning
            )

            errorLogs |> Array.iter (formatLog cliArgs.RootDir >> Log.error)
            let hasError = Array.isEmpty errorLogs |> not

            // Generate assembly and serialize info if precompile is selected
            let! exitCode =
                async {
                    match hasError, cliArgs.Precompile with
                    | false, true ->
                        let outPathsAndInlineExprs =
                            (Some(Map.empty, []), fableResults)
                            ||> List.fold (fun acc res ->
                                match acc, res with
                                | Some(outPaths, inlineExprs), Ok res ->
                                    let outPath =
                                        if res.HasOutput then
                                            Some res.OutPath
                                        else
                                            None

                                    Some(Map.add res.File outPath outPaths, res.InlineExprs :: inlineExprs)
                                | _ -> None
                            )

                        match outPathsAndInlineExprs with
                        | None -> return 1
                        | Some(outPaths, inlineExprs) ->
                            // Assembly generation is single threaded but I couldn't make it work in parallel with serialization
                            // (if I use Async.StartChild, assembly generation doesn't seem to start until serialization is finished)
                            let dllPath = PrecompiledInfoImpl.GetDllPath(projCracked.FableModulesDir)

                            Log.always ("Generating assembly...")

                            let! (diagnostics, result), ms =
                                Performance.measureAsync <| fun _ -> fableCompiler.CompileToFile(dllPath)

                            Log.always ($"Assembly generated in {ms}ms")

                            match result with
                            | Some ex ->
                                CodeServices.getFSharpDiagnostics diagnostics |> logErrors cliArgs.RootDir
                                Log.error (ex.Message)
                                return 1
                            | None ->
                                Log.always ($"Saving precompiled info...")
                                let! fableProj = fableCompiler.GetFableProject()

                                let _, ms =
                                    Performance.measure
                                    <| fun _ ->
                                        let inlineExprs = inlineExprs |> List.rev |> Array.concat

                                        let files =
                                            fableProj.ImplementationFiles
                                            |> Map.map (fun k v ->
                                                match Map.tryFind k outPaths with
                                                | Some outPath ->
                                                    {
                                                        RootModule = v.RootModule
                                                        OutPath = outPath
                                                    }
                                                | None ->
                                                    Fable.FableError($"Cannot find out path for precompiled file {k}")
                                                    |> raise
                                            )

                                        // An import of a fable-library path that starts with "../" is relative to the source file
                                        let fableLibDir =
                                            let path = projCracked.FableLibDir

                                            if not (IO.Path.IsPathRooted path) && Path.isRelativePath path then
                                                IO.Path.Combine(IO.Path.GetDirectoryName projCracked.ProjectFile, path)
                                                |> Path.normalizeFullPath
                                            else
                                                path

                                        PrecompiledInfoImpl.Save(
                                            files = files,
                                            inlineExprs = inlineExprs,
                                            compilerOptions = cliArgs.CompilerOptions,
                                            fableModulesDir = projCracked.FableModulesDir,
                                            fableLibDir = fableLibDir,
                                            packages = projCracked.Packages,
                                            references = projCracked.DllReferences
                                        )

                                Log.always ($"Precompiled info saved in {ms}ms")
                                return 0
                    | _ -> return 0
                }

            if not hasError && exitCode = 0 then
                if cliArgs.NoCache || writeEmptyOutputs projCracked parseStart fableResults then
                    setUnfinishedCompilation projCracked false

            // Generate rebar3 scaffold for BEAM target after successful compilation
            if cliArgs.CompilerOptions.Language = Beam && not hasError then
                // The last source file is the entry point of a Fable program: its module-level
                // actions compile to that module's main/0.
                let entryModule =
                    projCracked.SourceFiles
                    |> Array.last
                    |> fun f -> Pipeline.Beam.moduleName cliArgs f.NormalizedFullPath

                generateBeamScaffold cliArgs entryModule

            // Run process
            let exitCode, state =
                if hasError then
                    1
                else
                    exitCode
                |> checkRunProcess state projCracked

            let state =
                { state with
                    ProjectCrackedAndFableCompiler = Some(projCracked, fableCompiler)
                    PendingFiles =
                        if sourceReadFailed then
                            fableResults
                            |> List.choose (
                                function
                                | Error e -> Some e.File
                                | Ok _ -> None
                            )
                            |> set
                            |> Set.union filesToCompile
                            |> Set.union (errorLogs |> Array.choose (fun l -> l.FileName) |> set)
                            |> Set.toArray
                        elif state.PendingFiles.Length = 0 then
                            errorLogs |> Array.choose (fun l -> l.FileName) |> Array.distinct
                        else
                            state.PendingFiles
                }

            return
                {|
                    State = state
                    ErrorLogs = errorLogs
                    OtherLogs = otherLogs
                    ExitCode = exitCode
                    SourceReadFailed = sourceReadFailed
                |}
    }

type FileWatcherMsg =
    | FileChanged of path: string option
    | RetryUnreadFiles of cycle: int

let private unreadFilesRetryDelayMs = 500

let private maxIdleDelay = 5000

let private watchAsync (state: State) (watcher: Watcher) =
    let run (agent: MailboxProcessor<FileWatcherMsg>) =
        let addMessage cycle (filesWithEvent, retry) msg =
            match msg with
            | FileChanged event ->
                (filesWithEvent, Option.toList event)
                ||> List.fold (fun files file -> Set.add file files),
                retry
            | RetryUnreadFiles failedCycle -> filesWithEvent, retry || failedCycle = cycle

        let rec waitForQuiet cycle events =
            async {
                match! agent.TryReceive watcher.Delay with
                | Some msg -> return! waitForQuiet cycle (addMessage cycle events msg)
                | None -> return events
            }

        let compile (state: State) (cycle: int) (unreadChanges: ISet<string>) (changes: ISet<string>) =
            async {
                let changes =
                    if unreadChanges.Count = 0 then
                        changes
                    else
                        HashSet(Seq.append unreadChanges changes) :> ISet<_>

                let! result = compilationCycle state changes

                result.State.Watcher
                |> Option.iter (fun w -> Log.always $"Watching {File.relPathToCurDir w.Watcher.BasePath}")

                let cycle = cycle + 1

                if result.SourceReadFailed then
                    async {
                        do! Async.Sleep unreadFilesRetryDelayMs
                        agent.Post(RetryUnreadFiles cycle)
                    }
                    |> Async.Start

                // The failed cycle has already parsed a changed project file
                let unreadChanges =
                    match result.State.ProjectCrackedAndFableCompiler with
                    | Some(projCracked, _) when result.SourceReadFailed ->
                        let sourceFiles = HashSet projCracked.SourceFilePaths
                        HashSet(changes |> Seq.filter sourceFiles.Contains) :> ISet<_>
                    | _ -> HashSet() :> ISet<_>

                return result.State, cycle, unreadChanges
            }

        let rec loop (state: State) (watcher: Watcher) cycle unreadChanges idleDelay =
            async {
                let! msg = agent.TryReceive(idleDelay: int)

                let! filesWithEvent, retry =
                    match msg with
                    | Some(RetryUnreadFiles failedCycle) -> async.Return((Set.empty, failedCycle = cycle))
                    | Some msg -> addMessage cycle (Set.empty, false) msg |> waitForQuiet cycle
                    | None when (fst (watcher.TakeChanges Set.empty)).Count > 0 -> waitForQuiet cycle (Set.empty, false)
                    | None -> async.Return(Set.empty, false)

                let changes, newWatcher = watcher.TakeChanges filesWithEvent

                if changes.Count = 0 && not retry then
                    return! loop state watcher cycle unreadChanges (min maxIdleDelay (idleDelay * 2))
                else
                    if changes.Count > 0 then
                        Log.verbose (
                            lazy $"""Changes:{Log.newLine}    {changes |> String.concat $"{Log.newLine}    "}"""
                        )

                    let! state, cycle, unreadChanges =
                        compile { state with Watcher = Some newWatcher } cycle unreadChanges changes

                    return! start state cycle unreadChanges
            }

        and start (state: State) cycle unreadChanges =
            match state.Watcher with
            | Some watcher -> loop state watcher cycle unreadChanges 500
            | None -> async.Zero()

        async {
            watcher.Watcher.OnChange <- FileChanged >> agent.Post
            // The project file can change during the first parse
            let _, watcher =
                { watcher with Versions = Map [ state.CliArgs.ProjectFile, FileVersion.Unknown ] }.TakeChanges Set.empty

            let! state, cycle, unreadChanges =
                compile { state with Watcher = Some watcher } 0 (HashSet()) (HashSet())

            return! start state cycle unreadChanges
        }

    // The watcher remains active, leave only on fatal errors
    Async.FromContinuations(fun (_onSuccess, onError, _onCancel) ->
        let agent = new MailboxProcessor<FileWatcherMsg>(run)
        agent.Error.Add onError
        agent.Start()
    )

let startCompilationAsync state =
    async {
        try
            let state =
                match state.CliArgs.RunProcess with
                | Some runProc when runProc.IsFast -> { state with CliArgs = runProcessAndForget state.CliArgs runProc }
                | _ -> state

            // Initialize changes with an empty set
            let changes = HashSet() :> ISet<_>

            let! compilationResult =
                match state.Watcher with
                | None -> compilationCycle state changes
                | Some watcher -> watchAsync state watcher

            // TODO: We should propably keep them separated and even use a DUs to represents
            // logs using one case per level
            // type LogEntry =
            //      | Error of LogData
            //      | Warning of LogData
            // but for now we are just rebuilding a single array because I don't know how to
            // adapt the integrations tests suits
            // Perhaps, we should make the integration tests code more simple
            let logs = Array.append compilationResult.ErrorLogs compilationResult.OtherLogs

            match compilationResult.ExitCode with
            | 0 -> return Ok(compilationResult.State, logs)
            | _ -> return Error("Compilation failed", logs)

        with
        | Fable.FableError e -> return Error(e, [||])
        | exn -> return raise exn
    }
