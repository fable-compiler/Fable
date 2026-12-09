module Fable.Compiler.Util

#nowarn "3391"

open System
open System.Threading

type RunProcess(exeFile: string, args: string list, ?watch: bool, ?fast: bool) =
    member _.ExeFile = exeFile
    member _.Args = args
    member _.IsWatch = defaultArg watch false
    member _.IsFast = defaultArg fast false

type CliArgs =
    {
        ProjectFile: string
        RootDir: string
        OutDir: string option
        IsWatch: bool
        Precompile: bool
        PrecompiledLib: string option
        PrintAst: bool
        FableLibraryPath: string option
        Configuration: string
        NoRestore: bool
        NoCache: bool
        NoGitignore: bool
        NoParallelTypeCheck: bool
        SourceMaps: bool
        SourceMapsRoot: string option
        Exclude: string list
        Replace: Map<string, string>
        RunProcess: RunProcess option
        CompilerOptions: Fable.CompilerOptions
        Verbosity: Fable.Verbosity
    }

    member this.ProjectFileAsRelativePath =
        IO.Path.GetRelativePath(this.RootDir, this.ProjectFile)

    member this.RunProcessEnv =
        let nodeEnv =
            match this.Configuration with
            | "Release" -> "production"
            // | "Debug"
            | _ -> "development"

        [ "NODE_ENV", nodeEnv ]

type private TypeInThisAssembly = class end

type Agent<'T> private (mbox: MailboxProcessor<'T>, cts: CancellationTokenSource) =
    static member Start(f: 'T -> unit) =
        let cts = new CancellationTokenSource()

        new Agent<'T>(
            MailboxProcessor<'T>
                .Start(
                    (fun mb ->
                        let rec loop () =
                            async {
                                let! msg = mb.Receive()
                                f msg
                                return! loop ()
                            }

                        loop ()
                    ),
                    cancellationToken = cts.Token
                ),
            cts
        )

    member _.Post msg = mbox.Post msg

    interface IDisposable with
        member _.Dispose() =
            (mbox :> IDisposable).Dispose()
            cts.Cancel()

[<RequireQualifiedAccess>]
module Log =
    open Microsoft.Extensions.Logging
    open Microsoft.Extensions.Logging.Abstractions

    let mutable logger: ILogger = NullLogger.Instance
    let mutable private verbosity = Fable.Verbosity.Normal

    let setLogger v newLogger =
        verbosity <- v
        logger <- newLogger

    let newLine = Environment.NewLine

    let isVerbose () = verbosity = Fable.Verbosity.Verbose
    let always (msg: string) = logger.LogInformation msg

    let verbose (msg: Lazy<string>) =
        if isVerbose () then
            always msg.Value

    let warning (msg: string) = logger.LogWarning msg

    let error (msg: string) = logger.LogError msg

    let mutable private femtoMsgShown = false

    let info (msg: string) = logger.LogInformation msg

    let log (sev: Fable.Severity) (msg: string) =
        match sev with
        | Fable.Severity.Info -> info msg
        | Fable.Severity.Warning -> warning msg
        | Fable.Severity.Error -> error msg

    let showFemtoMsg (show: unit -> bool) : unit =
        if not femtoMsgShown && verbosity <> Fable.Verbosity.Silent then
            if show () then
                femtoMsgShown <- true

                "Some Nuget packages contain information about NPM dependencies that can be managed by Femto: https://github.com/Zaid-Ajaj/Femto"
                |> logger.LogInformation

module File =
    open System.IO

    let defaultFileExt usesOutDir (language: Fable.Language) =
        let fileExt =
            match language with
            | Fable.TypeScript -> ".ts"
            | Fable.Python -> ".py"
            | Fable.Php -> ".php"
            | Fable.Dart -> ".dart"
            | Fable.Rust -> ".rs"
            | Fable.Beam -> ".erl"
            | Fable.JavaScript -> ".js"

        match language, usesOutDir with
        | Fable.Python, _ -> fileExt // Extension will always be .py for Python
        | Fable.Beam, _ -> fileExt // Extension will always be .erl for Beam
        | _, true -> fileExt
        | _ -> ".fs" + fileExt

    // Some Fable JS packages have native files with same name as the F# file
    // so we need to use the default extension .fs.js to prevent conflicts.
    // We should avoid this practice for other languages (Rust, Python...).
    let changeExtensionButUseDefaultExtensionInFableModules lang isInFableModules filePath fileExt =
        let fileExt =
            if isInFableModules then
                defaultFileExt false lang
            else
                fileExt

        Fable.Path.ChangeExtension(filePath, fileExt)

    let relPathToCurDir (path: string) =
        if String.IsNullOrEmpty(path) then
            ""
        else
            Path.GetRelativePath(Directory.GetCurrentDirectory(), path)

    /// File.ReadAllText fails with locked files. See https://stackoverflow.com/a/1389172
    let readAllTextNonBlocking (path: string) =
        if File.Exists(path) then
            use fileStream =
                new FileStream(path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite)

            use textReader = new StreamReader(fileStream)
            textReader.ReadToEnd()
        else
            Log.always ("File does not exist: " + path)
            ""

    let readAllTextNonBlockingAsync (path: string) =
        async {
            if File.Exists(path) then
                use fileStream =
                    new FileStream(path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite)

                use textReader = new StreamReader(fileStream)
                let! text = textReader.ReadToEndAsync() |> Async.AwaitTask
                return text
            else
                Log.always ("File does not exist: " + path)
                return ""
        }

    let rec tryFindNonEmptyDirectoryUpwards
        (opts:
            {|
                matches: string list
                exclude: string list
            |})
        dir
        =
        let tryParent () =
            let parent = Directory.GetParent(dir)

            if isNull parent then
                None
            else
                tryFindNonEmptyDirectoryUpwards opts parent.FullName

        let curDir = Path.GetFileName(dir)

        if
            opts.exclude
            |> List.exists (fun e -> String.Equals(curDir, e, StringComparison.OrdinalIgnoreCase))
        then
            tryParent ()
        else
            opts.matches
            |> List.tryPick (fun dirName ->
                let dirPath = Path.Combine(dir, dirName)

                if Directory.Exists(dirPath) then
                    Some dirPath
                else
                    None
            )
            |> Option.orElseWith tryParent

    let rec tryFindUpwards fileName dir =
        let filePath = Path.Combine(dir, fileName)

        if File.Exists(filePath) then
            Some filePath
        else
            let parent = Directory.GetParent(dir)

            if isNull parent then
                None
            else
                tryFindUpwards fileName parent.FullName

    let rec tryFindPackageJsonDir dir =
        tryFindUpwards "package.json" dir
        |> Option.map (fun file -> Path.GetDirectoryName(file))

    let tryNodeModulesBin workingDir exeFile =
        tryFindPackageJsonDir workingDir
        |> Option.bind (fun pkgJsonDir ->
            let nodeModulesBin = Path.Join(pkgJsonDir, "node_modules", ".bin", exeFile)

            if File.Exists(nodeModulesBin) then
                Path.GetRelativePath(workingDir, nodeModulesBin) |> Some
            else
                None
        )

    /// System.IO.GetFullPath doesn't change the case of the argument in case insensitive file systems
    /// even if it doesn't match the actual path, causing unexpected issues when comparing files later.
    // From https://stackoverflow.com/a/326153
    // See https://github.com/fable-compiler/Fable/issues/2277#issuecomment-737748220
    // and https://github.com/fable-compiler/Fable/issues/2293#issuecomment-738134611
    let getExactFullPath (pathName: string) =
        let rec getExactPath (pathName: string) =
            if not (File.Exists pathName || Directory.Exists pathName) then
                pathName
            else
                let di = DirectoryInfo(pathName)

                if not (isNull di.Parent) then
                    Path.Combine(getExactPath di.Parent.FullName, di.Parent.GetFileSystemInfos(di.Name).[0].Name)
                else
                    di.Name.ToUpper()

        // Path.GetFullPath have issues with paths wrapped in quotes
        // See https://github.com/fable-compiler/Fable/pull/4262#issuecomment-3563776069
        let trimQuotes (path: string) =
            if String.IsNullOrEmpty(path) then
                path
            elif
                (path.StartsWith('"') && path.EndsWith('"'))
                || (path.StartsWith('\'') && path.EndsWith('\''))
            then
                path.[1 .. path.Length - 2]
            else
                path

        pathName |> trimQuotes |> Path.GetFullPath |> getExactPath

    /// FAKE and other tools clean dirs but don't remove them, so check whether it doesn't exist or it's empty
    let isDirectoryEmpty dir =
        not (Directory.Exists(dir))
        || Directory.EnumerateFileSystemEntries(dir) |> Seq.isEmpty

    let safeDelete path =
        try
            File.Delete(path)
        with _ ->
            ()

    let rnd = Random()

    let withLock (dir: string) (action: unit -> 'T) =
        let mutable fileCreated = false
        let lockFile = Path.Join(dir, "fable.lock")
        let waitMs = 1000
        let timeoutMs = waitMs * 60 * 10
        let maxAttempts = 3

        try
            // When processes run in parallel very closely, it may happen both try to create the lock file
            // at the very exact time, in that case wait a random amount of ms and try again
            let mutable attempt = 1

            while not fileCreated && attempt <= maxAttempts do
                try
                    Directory.CreateDirectory dir |> ignore

                    let mutable waitedMs = 0

                    while File.Exists(lockFile) do
                        if waitedMs = 0 then
                            // If the lock is too old assume it's there because of a failed compilation
                            let creationTime = File.GetCreationTime(lockFile)

                            if (DateTime.Now - creationTime).TotalMilliseconds > float timeoutMs then
                                Log.always $"Found old lock file %s{relPathToCurDir lockFile} (%O{creationTime})"

                                try
                                    File.Delete(lockFile)
                                with _ ->
                                    ()
                            else
                                Log.always $"Directory is locked, waiting for max %d{timeoutMs / 1000}s"

                                Log.always $"If compiler gets stuck, delete %s{relPathToCurDir lockFile}"
                        elif waitedMs >= timeoutMs then
                            Fable.AST.Fable.FableError "LockTimeOut" |> raise

                        waitedMs <- waitedMs + waitMs
                        Thread.Sleep(millisecondsTimeout = waitMs)

                    use _ = File.Create(lockFile)
                    fileCreated <- true
                with _ ->
                    if attempt >= maxAttempts then
                        reraise ()
                    else
                        attempt <- attempt + 1
                        let waitMs = 100 * (rnd.Next(10) + 1)
                        Thread.Sleep(millisecondsTimeout = waitMs)

            action ()
        finally
            try
                if fileCreated then
                    File.Delete(lockFile)
            with e ->
                Log.always $"Could not delete lock file: %s{lockFile} (%s{e.Message})"

[<RequireQualifiedAccess>]
module Process =
    open System.Runtime
    open System.Diagnostics

    let isWindows () =
        InteropServices.RuntimeInformation.IsOSPlatform(InteropServices.OSPlatform.Windows)

    // Adapted from https://stackoverflow.com/a/22210859
    let tryFindInPath (exec: string) =
        let isWindows = isWindows ()

        let exec =
            if isWindows then
                exec + ".exe"
            else
                exec

        Environment
            .GetEnvironmentVariable("PATH")
            .Split(
                if isWindows then
                    ';'
                else
                    ':'
            )
        |> Array.tryPick (fun dir ->
            let execPath = IO.Path.Combine(dir, exec)

            if IO.File.Exists execPath then
                Some execPath
            else
                None
        )

    let findInPath (exec: string) =
        match tryFindInPath exec with
        | Some exec -> exec
        | None -> failwith $"Cannot find %s{exec} in PATH"

    let getCurrentAssembly () = typeof<TypeInThisAssembly>.Assembly

    let addToPath (dir: string) =
        let currentPath = Environment.GetEnvironmentVariable("PATH")

        IO.Path.GetFullPath(dir)
        + (if isWindows () then
               ";"
           else
               ":")
        + currentPath

    // Adapted from https://github.com/enricosada/dotnet-proj-info/blob/1e6d0521f7f333df7eff3148465f7df6191e0201/src/dotnet-proj/Program.fs#L155
    let private startProcess redirectOutput (envVars: (string * string) list) workingDir exePath (args: string list) =
        let exePath, args =
            if isWindows () then
                "cmd", "/C" :: exePath :: args
            else
                exePath, args

        // TODO: We should use cliArgs.RootDir instead of Directory.GetCurrentDirectory here but it's only informative
        // so let's leave it as is for now to avoid having to pass the cliArgs through all the call sites
        if not redirectOutput then
            Log.always $"""%s{File.relPathToCurDir workingDir}> %s{exePath} %s{String.concat " " args}"""

        let psi = ProcessStartInfo(exePath)

        for arg in args do
            psi.ArgumentList.Add(arg)

        for (key, value) in envVars do
            psi.EnvironmentVariables.[key] <- value

        psi.WorkingDirectory <- workingDir
        psi.CreateNoWindow <- false
        psi.UseShellExecute <- false
        psi.RedirectStandardOutput <- redirectOutput

        // TODO: Make this output no logs if we've set silent verbosity
        Process.Start(psi)

    let kill (p: Process) =
        p.Refresh()

        if not p.HasExited then
            p.Kill(entireProcessTree = true)

    let mutable private runProcess: Process option = None

    let private killRunProcess () =
        runProcess
        |> Option.iter (fun p ->
            try
                kill p
            with _ ->
                ()
        )

    // Terminating Fable doesn't terminate the processes it spawned, so kill them when Fable exits.
    // SIGTERM is what IDEs and task runners send, and the runtime only intercepts it when registered.
    let private killRunProcessOnExit =
        lazy
            (AppDomain.CurrentDomain.ProcessExit.Add(fun _ -> killRunProcess ())

             if isWindows () then
                 Console.CancelKeyPress.AddHandler(ConsoleCancelEventHandler(fun _ _ -> killRunProcess ()))

                 let assemblyLoadContext =
                     getCurrentAssembly () |> Loader.AssemblyLoadContext.GetLoadContext

                 assemblyLoadContext.add_Unloading (fun _ -> killRunProcess ())

             Runtime.InteropServices.PosixSignalRegistration.Create(
                 Runtime.InteropServices.PosixSignal.SIGTERM,
                 (fun _ -> killRunProcess ())
             ))

    let private track (p: Process) =
        killRunProcessOnExit.Force() |> ignore
        runProcess <- Some p

    let private untrack (p: Process) =
        if runProcess = Some p then
            runProcess <- None

    let startWithEnv envVars =
        fun (workingDir: string) (exePath: string) (args: string list) ->
            try
                runProcess
                |> Option.iter (fun p ->
                    kill p
                    untrack p
                )

                startProcess false envVars workingDir exePath args |> track
            with ex ->
                Log.always ("Cannot run: " + ex.Message)

    let start (workingDir: string) (exePath: string) (args: string list) = startWithEnv [] workingDir exePath args

    let runSyncWithEnv envVars (workingDir: string) (exePath: string) (args: string list) =
        try
            let p = startProcess false envVars workingDir exePath args
            track p
            p.WaitForExit()
            untrack p
            p.ExitCode
        with ex ->
            Log.always ("Cannot run: " + ex.Message)
            Log.always (ex.StackTrace)
            -1

    let runSync (workingDir: string) (exePath: string) (args: string list) =
        runSyncWithEnv [] workingDir exePath args

    /// Environment for the `dotnet` processes Fable starts for itself, not for the user's --run commands
    let dotnetEnvVars () =
        // The dotnet CLI blocks on sending telemetry at exit, which can take seconds on a restricted network
        if isNull (Environment.GetEnvironmentVariable "DOTNET_CLI_TELEMETRY_OPTOUT") then
            [ "DOTNET_CLI_TELEMETRY_OPTOUT", "1" ]
        else
            []

    let runSyncWithOutputEnv envVars workingDir exePath args =
        let p = startProcess true envVars workingDir exePath args
        // Don't wait indefinitely to run process
        // This call is used to build local plugins, if the binary is used by another process this process will never end.
        p.WaitForExit 7000 |> ignore
        p.StandardOutput.ReadToEnd()

    let runSyncWithOutput workingDir exePath args =
        runSyncWithOutputEnv [] workingDir exePath args

[<RequireQualifiedAccess>]
module Async =
    let fold f (state: 'State) (xs: 'T seq) =
        async {
            let mutable state = state

            for x in xs do
                let! result = f state x
                state <- result

            return state
        }

    let map f x =
        async {
            let! x = x
            return f x
        }

    let tryPick (f: 'T -> Async<'Result option>) xs : Async<'Result option> =
        async {
            let mutable result: 'Result option = None

            for x in xs do
                match result with
                | Some _ -> ()
                | None ->
                    let! r = f x
                    result <- r

            return result
        }

    let orElse (f: unit -> Async<'T>) (x: Async<'T option>) : Async<'T> =
        async {
            let! x = x

            match x with
            | Some x -> return x
            | None -> return! f ()
        }

    let AwaitObservable (obs: IObservable<'T>) =
        Async.FromContinuations(fun (onSuccess, _onError, _onCancel) ->
            let mutable disp = Unchecked.defaultof<IDisposable>

            disp <-
                obs.Subscribe(fun v ->
                    disp.Dispose()
                    onSuccess (v)
                )
        )

    let ignore (_: 'a) = async { return () }

type PathResolver =
    abstract TryPrecompiledOutPath: sourceDir: string * relativePath: string -> string option

    abstract GetOrAddDeduplicateTargetDir: importDir: string * addTargetDir: (Set<string> -> string) -> string

module Imports =
    open System.Text.RegularExpressions
    open Fable

    let trimPath (path: string) =
        path.Replace("../", "").Replace("./", "").Replace(":", "")

    let isRelativePath (path: string) =
        path.StartsWith("./", StringComparison.Ordinal)
        || path.StartsWith("../", StringComparison.Ordinal)

    let isAbsolutePath (path: string) =
        path.StartsWith('/') || path.IndexOf(':') = 1

    let private tryGetDriveLetter (path: string) =
        if path.Length >= 2 && path[1] = ':' && Char.IsAsciiLetter path[0] then
            Some(Char.ToUpperInvariant path[0])
        else
            None

    let getRelativePath (path: string) (pathTo: string) =
        match tryGetDriveLetter path, tryGetDriveLetter pathTo with
        | Some drive, Some driveTo when drive <> driveTo -> pathTo.Replace('\\', '/')
        | _ ->
            let relPath = IO.Path.GetRelativePath(path, pathTo).Replace('\\', '/')

            if isRelativePath relPath || isAbsolutePath relPath then
                relPath
            else
                "./" + relPath

    let getTargetAbsolutePath (pathResolver: PathResolver) importPath projDir outDir =
        let importPath = Path.normalizePath importPath
        let outDir = Path.normalizePath outDir
        // It may happen the importPath is already in outDir, for example package sources in fable_modules folder.
        // (Case insensitive comparison because in some Windows build servers paths can start with C:/ or c:/)
        if importPath.StartsWith(outDir + "/", StringComparison.OrdinalIgnoreCase) then
            importPath
        else
            let importDir = Path.GetDirectoryName(importPath)

            let targetDir =
                pathResolver.GetOrAddDeduplicateTargetDir(
                    importDir,
                    fun currentTargetDirs ->
                        let relDir =
                            match getRelativePath projDir importDir |> trimPath with
                            // An ancestor of the project directory trims to "..", which would put its files
                            // outside outDir, so they go to a folder named after the ancestor
                            | ".." -> Path.GetFileName importDir
                            | relDir -> relDir

                        Path.Combine(outDir, relDir)
                        |> Naming.preventConflicts currentTargetDirs.Contains
                )

            let importFile = Path.GetFileName(importPath)
            Path.Combine(targetDir, importFile)

    let getTargetRelativePath pathResolver (importPath: string) targetDir projDir (outDir: string) =
        let absPath = getTargetAbsolutePath pathResolver importPath projDir outDir

        let relPath = getRelativePath targetDir absPath

        if isRelativePath relPath then
            relPath
        else
            "./" + relPath

    let getImportPath pathResolver sourcePath targetPath projDir outDir (importPath: string) =
        let macro, importPath =
            let m = Regex.Match(importPath, @"^\${(\w+)}[\/\\]?")

            if m.Success then
                Some m.Groups.[1].Value, importPath.[m.Length ..]
            else
                None, importPath

        match macro, outDir with
        | Some "outPath", _ -> "./" + importPath
        // Not entirely correct but not sure what to do with outDir macro if there's no outDir
        | Some "outDir", None -> "./" + importPath
        | Some "outDir", Some outDir ->
            let importPath = Path.Combine(outDir, importPath)
            let targetDir = Path.GetDirectoryName(targetPath)
            getRelativePath targetDir importPath
        | Some "entryDir", _ ->
            let importPath = Path.Combine(projDir, importPath)
            let targetDir = Path.GetDirectoryName(targetPath)
            getRelativePath targetDir importPath
        | Some macro, _ -> failwith $"Unknown import macro: %s{macro}"
        | None, None ->
            if isAbsolutePath importPath then
                let sourceDir = Path.GetDirectoryName(sourcePath)
                getRelativePath sourceDir importPath
            else
                importPath
        | None, Some outDir ->
            let sourceDir = Path.GetDirectoryName(sourcePath)
            let targetDir = Path.GetDirectoryName(targetPath)

            let importPath =
                if isRelativePath importPath then
                    Path.Combine(sourceDir, importPath) |> Path.normalizeFullPath
                else
                    importPath

            if isAbsolutePath importPath then
                if
                    importPath.EndsWith(".fs", StringComparison.Ordinal)
                    || importPath.EndsWith(".fsx", StringComparison.Ordinal)
                    || importPath.EndsWith(".rs", StringComparison.Ordinal)
                then
                    getTargetRelativePath pathResolver importPath targetDir projDir outDir
                else
                    getRelativePath targetDir importPath
            else
                importPath

module Observable =
    type SingleObservable<'T>(dispose: unit -> unit) =
        let mutable listener: IObserver<'T> option = None

        member _.Trigger v =
            match listener with
            | Some lis -> lis.OnNext v
            | None -> ()

        interface IObservable<'T> with
            member _.Subscribe w =
                listener <- Some w

                { new IDisposable with
                    member _.Dispose() = dispose ()
                }

    let throttle (ms: int) (obs: IObservable<'T>) =
        { new IObservable<'T array> with
            member _.Subscribe w =
                let events = ResizeArray()
                let timer = new Timers.Timer(float ms, AutoReset = false)

                timer.Elapsed.Add(fun _ ->
                    let evs = events.ToArray()
                    events.Clear()
                    w.OnNext(evs)
                )

                let disp =
                    obs.Subscribe(fun v ->
                        events.Add(v)
                        timer.Stop()
                        timer.Start()
                    )

                { new IDisposable with
                    member _.Dispose() =
                        timer.Dispose()
                        disp.Dispose()
                }
        }

[<AutoOpen>]
module ResultCE =
    type ResultBuilder() =
        member _.Zero = Ok()
        member _.Bind(v, f) = Result.bind f v
        member _.Return v = Ok v
        member _.ReturnFrom v = v

    let result = ResultBuilder()

module Json =
    open System.IO
    open System.Text.Json
    open System.Text.Json.Serialization
    open System.Collections.Generic
    open Fable.AST

    // TODO: Check which other parameters are accepted by attributes (arrays?)
    [<Struct>]
    type AttParam =
        | Int of intValue: int
        | Float of floatValue: float
        | Bool of boolValue: bool
        | String of stringValue: string

        static member From(values: obj list) =
            (Ok [], values)
            ||> List.fold (fun res (v: obj) ->
                res
                |> Result.bind (fun acc ->
                    match v with
                    | :? int as v -> (Int v) :: acc |> Ok
                    | :? float as v -> (Float v) :: acc |> Ok
                    | :? bool as v -> (Bool v) :: acc |> Ok
                    | :? string as v -> (String v) :: acc |> Ok
                    | _ -> Error $"Cannot serialize attribute param of type %s{v.GetType().FullName}"
                )
            )
            |> function
                | Ok values -> List.rev values
                | Error msg ->
                    Log.warning msg
                    []

        member this.Value =
            match this with
            | Int v -> box v
            | Float v -> box v
            | Bool v -> box v
            | String v -> box v

    type DoubleConverter() =
        inherit JsonConverter<float>()

        override _.Read(reader, _typeToConvert, _options) =
            if reader.TokenType = JsonTokenType.String then
                match reader.GetString() with
                | "+Infinity" -> Double.PositiveInfinity
                | "-Infinity" -> Double.NegativeInfinity
                | _ -> Double.NaN
            else
                reader.GetDouble()

        override _.Write(writer, value, _options) =
            if Double.IsPositiveInfinity(value) then
                writer.WriteStringValue("+Infinity")
            elif Double.IsNegativeInfinity(value) then
                writer.WriteStringValue("-Infinity")
            elif Double.IsNaN(value) then
                writer.WriteStringValue("NaN")
            else
                writer.WriteNumberValue(value)

    type StringPoolReader(pool: string array) =
        inherit JsonConverter<string>()

        override _.Read(reader, _typeToConvert, _options) =
            let i = reader.GetInt32()
            pool.[i]

        override _.Write(_writer, _value, _options) = failwith "Read only"

    type StringPoolWriter() =
        inherit JsonConverter<string>()
        let pool = Dictionary<string, int>()

        member _.GetPool() =
            pool
            |> Seq.toArray
            |> Array.sortBy (fun kv -> kv.Value)
            |> Array.map (fun kv -> kv.Key)

        override _.Read(reader, _typeToConvert, _options) = failwith "Write only"

        override _.Write(writer, value, _options) =
            let i =
                match pool.TryGetValue(value) with
                | true, i -> i
                | false, _ ->
                    let i = pool.Count
                    pool.Add(value, i)
                    i

            writer.WriteNumberValue(i)

    // TODO: When upgrading to net6, check if we still need FSharp.SystemTextJson
    let private getOptions () =
        // The default depth (64) is not enough, using 1024 that hopefully
        // should still prevent StackOverflow exceptions
        let jsonOptions = JsonSerializerOptions(MaxDepth = 1024)
        jsonOptions.Converters.Add(DoubleConverter())
        // JsonUnionEncoding.InternalTag serializes unions in a more compact way, as Thoth.Json
        jsonOptions.Converters.Add(JsonFSharpConverter(unionEncoding = JsonUnionEncoding.InternalTag))

        jsonOptions

    let read<'T> (path: string) =
        let jsonReadOnlySpan: ReadOnlySpan<byte> = File.ReadAllBytes(path)
        JsonSerializer.Deserialize<'T>(jsonReadOnlySpan, getOptions ())

    let write (path: string) (data: 'T) : unit =
        use fileStream = new FileStream(path, FileMode.Create)
        use writer = new Utf8JsonWriter(fileStream)
        JsonSerializer.Serialize(writer, data, getOptions ())

    let readWithStringPool<'T> (path: string) =
        let strings =
            let ext = Path.GetExtension(path)

            let path = path.[0 .. path.Length - ext.Length - 1] + "_strings.json"

            let jsonReadOnlySpan: ReadOnlySpan<byte> = File.ReadAllBytes(path)
            JsonSerializer.Deserialize<string array>(jsonReadOnlySpan)

        let options = getOptions ()
        options.Converters.Add(StringPoolReader(strings))
        let jsonReadOnlySpan: ReadOnlySpan<byte> = File.ReadAllBytes(path)
        JsonSerializer.Deserialize<'T>(jsonReadOnlySpan, options)

    let writeWithStringPool (path: string) (data: 'T) : unit =
        let pool = StringPoolWriter()

        do
            let options = getOptions ()
            options.Converters.Add(pool)
            use fileStream = new FileStream(path, FileMode.Create)
            use writer = new Utf8JsonWriter(fileStream)
            JsonSerializer.Serialize(writer, data, options)

        do
            let pool = pool.GetPool()
            let ext = Path.GetExtension(path)

            let path = path.[0 .. path.Length - ext.Length - 1] + "_strings.json"

            use fileStream = new FileStream(path, FileMode.Create)
            use writer = new Utf8JsonWriter(fileStream)
            // Only serializing a string array, no need for special options here
            JsonSerializer.Serialize(writer, pool)

module Performance =
    let measure (f: unit -> 'a) =
        let sw = Diagnostics.Stopwatch.StartNew()
        let res = f ()
        sw.Stop()
        res, sw.ElapsedMilliseconds

    let measureAsync (f: unit -> Async<'a>) =
        async {
            let sw = Diagnostics.Stopwatch.StartNew()
            let! res = f ()
            sw.Stop()
            return res, sw.ElapsedMilliseconds
        }

// Make sure chunks are sorted the same way when serialized
// and in Array.BinarySearch below
type StringOrdinalComparer() =
    interface System.Collections.Generic.IComparer<string> with
        member _.Compare(x: string, y: string) : int = String.CompareOrdinal(x, y)

type PrecompiledFileJson =
    {
        RootModule: string
        OutPath: string option
    }

type PrecompiledPackageJson =
    {
        PackageId: string
        Version: string
    }

type PrecompiledReferenceJson =
    {
        Name: string
        Path: string
        PackageId: string option
        Version: string option
    }

type PrecompiledInfoJson =
    {
        CompilerVersion: string
        CompilerOptions: Fable.CompilerOptions
        FableLibDir: string
        Files: Map<string, PrecompiledFileJson>
        InlineExprHeaders: string array
        Packages: PrecompiledPackageJson array
        References: PrecompiledReferenceJson array
    }

type PrecompiledInfoImpl(fableModulesDir: string, info: PrecompiledInfoJson) =
    let dic =
        System.Collections.Concurrent.ConcurrentDictionary<int, Lazy<Map<string, Fable.InlineExpr>>>()

    let comparer = StringOrdinalComparer()
    let dllPath = PrecompiledInfoImpl.GetDllPath(fableModulesDir)
    let baseDir = PrecompiledInfoImpl.GetBaseDir(fableModulesDir)

    let resolve (path: string) =
        if IO.Path.IsPathRooted path then
            path
        else
            IO.Path.Combine(baseDir, path) |> Fable.Path.normalizeFullPath

    let files =
        info.Files
        |> Map.map (fun _ file -> { file with OutPath = file.OutPath |> Option.map resolve })

    // A fable-library that is not a directory (a package name) has no "./" or "../" prefix
    let fableLibDir =
        if Fable.Path.isRelativePath info.FableLibDir then
            resolve info.FableLibDir
        else
            info.FableLibDir

    let references =
        info.References
        |> Array.map (fun reference -> { reference with Path = resolve reference.Path })

    member _.CompilerVersion = info.CompilerVersion
    member _.CompilerOptions = info.CompilerOptions
    member _.Files = files
    member _.FableLibDir = fableLibDir
    member _.Packages = info.Packages
    member _.References = references
    member _.DllPath = dllPath

    member _.TryPrecompiledOutPath(normalizedFullPath: string) =
        Map.tryFind normalizedFullPath files |> Option.bind (fun f -> f.OutPath)

    static member private GetBaseDir(fableModulesDir: string) : string =
        Fable.Path.normalizeFullPath fableModulesDir |> IO.Path.GetDirectoryName

    static member private ToRelativePath(baseDir: string, isDir: bool, path: string) : string =
        if IO.Path.IsPathRooted path then
            Fable.Path.getRelativeFileOrDirPath true baseDir isDir (Fable.Path.normalizeFullPath path)
            |> Fable.Path.normalizePath
        else
            path

    static member GetDllPath(fableModulesDir: string) : string =
        IO.Path.Combine(fableModulesDir, Fable.Naming.fablePrecompile + ".dll")
        |> Fable.Path.normalizeFullPath

    interface Fable.Transforms.State.PrecompiledInfo with
        member _.DllPath = dllPath

        member _.TryGetRootModule(normalizedFullPath) =
            Map.tryFind normalizedFullPath info.Files |> Option.map (fun f -> f.RootModule)

        member _.TryGetInlineExpr(memberUniqueName) =
            let index = Array.BinarySearch(info.InlineExprHeaders, memberUniqueName, comparer)

            let index =
                if index < 0 then
                    ~~~index - 1
                else
                    index
            // We use lazy to prevent two threads from deserializing the inline expressions simultaneously
            // http://reedcopsey.com/2011/01/16/concurrentdictionarytkeytvalue-used-with-lazyt/
            let map =
                dic.GetOrAdd(
                    index,
                    fun _ ->
                        lazy
                            PrecompiledInfoImpl.GetInlineExprsPath(fableModulesDir, index)
                            |> Json.readWithStringPool<(string * Fable.InlineExpr) array>
                            |> Map
                )

            Map.tryFind memberUniqueName map.Value

    static member GetPath(fableModulesDir) =
        IO.Path.Combine(fableModulesDir, "precompiled_info.json")

    static member private GetReferencesDir(fableModulesDir: string) : string =
        IO.Path.Combine(fableModulesDir, "references") |> Fable.Path.normalizeFullPath

    static member private IsPlugin(dllPath: string) : bool =
        use stream = IO.File.OpenRead dllPath
        use reader = new System.Reflection.PortableExecutable.PEReader(stream)

        let metadata =
            System.Reflection.Metadata.PEReaderExtensions.GetMetadataReader reader

        metadata.AssemblyReferences
        |> Seq.exists (fun handle -> metadata.GetString(metadata.GetAssemblyReference(handle).Name) = "Fable.AST")

    static member private IsListedReference(dllPath: string) : bool =
        try
            not (PrecompiledInfoImpl.IsPlugin dllPath)
        with
        | :? IO.IOException
        | :? UnauthorizedAccessException
        | :? BadImageFormatException
        | :? InvalidOperationException as ex ->
            Log.warning $"The reference %s{dllPath} is not in the precompiled info: %s{ex.Message}"
            false

    static member private GetPackage(dllPath: string) : string option * string option =
        // The NuGet cache has <id>/<version>/<id>.nuspec and <id>/<version>/lib/<framework>/<name>.dll
        let packageDir =
            IO.Path.Combine(IO.Path.GetDirectoryName dllPath, "..", "..")
            |> IO.Path.GetFullPath

        let nuspec =
            match IO.Path.GetDirectoryName packageDir with
            | null -> None
            | idDir ->
                let nuspec = IO.Path.Combine(packageDir, IO.Path.GetFileName idDir + ".nuspec")

                if IO.File.Exists nuspec then
                    Some nuspec
                else
                    None

        let tryChild (name: string) (element: System.Xml.Linq.XElement) =
            element.Elements() |> Seq.tryFind (fun child -> child.Name.LocalName = name)

        try
            let metadata =
                nuspec
                |> Option.bind (fun nuspec -> System.Xml.Linq.XDocument.Load(nuspec).Root |> tryChild "metadata")

            match metadata |> Option.bind (tryChild "id"), metadata |> Option.bind (tryChild "version") with
            | Some id, Some version -> Some id.Value, Some version.Value
            | _ -> None, None
        with
        | :? System.Xml.XmlException
        | :? IO.IOException
        | :? UnauthorizedAccessException -> None, None

    static member private CopyReferences
        (fableModulesDir: string, references: string array)
        : PrecompiledReferenceJson array
        =
        let referencesDir = PrecompiledInfoImpl.GetReferencesDir(fableModulesDir)
        let baseDir = PrecompiledInfoImpl.GetBaseDir(fableModulesDir)

        let references =
            references
            |> Array.filter PrecompiledInfoImpl.IsListedReference
            |> Array.sortBy IO.Path.GetFileName

        if IO.Directory.Exists referencesDir then
            IO.Directory.Delete(referencesDir, true)

        if not (Array.isEmpty references) then
            IO.Directory.CreateDirectory referencesDir |> ignore

        references
        |> Array.map (fun dllPath ->
            let copy = IO.Path.Combine(referencesDir, IO.Path.GetFileName dllPath)
            let packageId, version = PrecompiledInfoImpl.GetPackage dllPath
            IO.File.Copy(dllPath, copy, true)

            {
                Name = IO.Path.GetFileNameWithoutExtension dllPath
                Path = PrecompiledInfoImpl.ToRelativePath(baseDir, false, copy)
                PackageId = packageId
                Version = version
            }
        )

    static member GetInlineExprsPath(fableModulesDir, index: int) =
        IO.Path.Combine(fableModulesDir, "inline_exprs", $"inline_exprs_%d{index}.json")

    /// A second copy of the same chunk for fable-standalone: the compact form above leans on
    /// System.Text.Json and a side string pool, neither of which survives being Fable-compiled.
    static member GetBrowserInlineExprsPath(fableModulesDir, index: int) =
        IO.Path.Combine(fableModulesDir, "inline_exprs", $"inline_exprs_%d{index}.browser.json")

    static member private Read<'T>(fableModulesDir: string) : 'T =
        try
            PrecompiledInfoImpl.GetPath(fableModulesDir) |> Json.read<'T>
        with e ->
            Fable.AST.Fable.FableError($"Cannot load precompiled info from %s{fableModulesDir}: %s{e.Message}")
            |> raise

    static member ReadCompilerVersion(fableModulesDir: string) : string =
        PrecompiledInfoImpl.Read<{| CompilerVersion: string |}>(fableModulesDir).CompilerVersion

    static member Load(fableModulesDir: string) =
        PrecompiledInfoImpl(fableModulesDir, PrecompiledInfoImpl.Read<PrecompiledInfoJson> fableModulesDir)

    static member Save
        (
            files,
            inlineExprs: (string * Fable.InlineExpr) array,
            compilerOptions,
            fableModulesDir,
            fableLibDir,
            ?packages,
            ?references
        )
        =
        let comparer =
            StringOrdinalComparer() :> System.Collections.Generic.IComparer<string>

        let inlineExprs =
            inlineExprs
            |> Array.sortWith (fun (x, _) (y, _) -> comparer.Compare(x, y))
            |> Array.chunkBySize 500 // This number is taken a bit arbitrarily based on tests
            |> Array.mapi (fun i chunk -> i, chunk)

        do
            PrecompiledInfoImpl.GetInlineExprsPath(fableModulesDir, 0)
            |> IO.Path.GetDirectoryName
            |> IO.Directory.CreateDirectory
            |> ignore

        inlineExprs
        |> Array.Parallel.iter (fun (i, chunk) ->
            let path = PrecompiledInfoImpl.GetInlineExprsPath(fableModulesDir, i)

            Json.writeWithStringPool path chunk

            IO.File.WriteAllText(
                PrecompiledInfoImpl.GetBrowserInlineExprsPath(fableModulesDir, i),
                Fable.BrowserInlineExprs.toString chunk
            )
        )

        let precompiledInfoPath = PrecompiledInfoImpl.GetPath(fableModulesDir)

        let inlineExprHeaders = inlineExprs |> Array.map (snd >> Array.head >> fst)

        let baseDir = PrecompiledInfoImpl.GetBaseDir(fableModulesDir)

        let files =
            files
            |> Map.map (fun _ (file: PrecompiledFileJson) ->
                { file with
                    OutPath =
                        file.OutPath
                        |> Option.map (fun path -> PrecompiledInfoImpl.ToRelativePath(baseDir, false, path))
                }
            )

        {
            CompilerVersion = Fable.Literals.VERSION
            CompilerOptions = compilerOptions
            Files = files
            FableLibDir = PrecompiledInfoImpl.ToRelativePath(baseDir, true, fableLibDir)
            InlineExprHeaders = inlineExprHeaders
            Packages = defaultArg packages [||]
            References = PrecompiledInfoImpl.CopyReferences(fableModulesDir, defaultArg references [||])
        }
        |> Json.write precompiledInfoPath

module Reflection =
    let loadType (cliArgs: CliArgs) (r: Fable.Transforms.State.PluginRef) : Type =
        /// Prevent ReflectionTypeLoadException
        /// From http://stackoverflow.com/a/7889272
        let getTypes (asm: System.Reflection.Assembly) =
            let mutable types: Option<Type array> = None

            try
                types <- Some(asm.GetTypes())
            with :? System.Reflection.ReflectionTypeLoadException as e ->
                types <- Some e.Types

            match types with
            | None -> Seq.empty
            | Some types -> types |> Seq.filter ((<>) null)

        // The assembly may be already loaded, so use `LoadFrom` which takes
        // the copy in memory unlike `LoadFile`, see: http://stackoverflow.com/a/1477899
        // If the DLL path points to a reference assembly (obj/<config>/<tfm>/ref/), redirect
        // to the actual implementation DLL in bin/, since reference assemblies have no method
        // bodies and Activator.CreateInstance will fail when trying to invoke constructors.
        let dllPath =
            let normalizedPath = r.DllPath.Replace('\\', '/')

            let m =
                System.Text.RegularExpressions.Regex.Match(normalizedPath, @"(/obj/)([^/]+/[^/]+/)ref/")

            if m.Success then
                let candidate = normalizedPath.Replace(m.Value, m.Result("/bin/$2"))

                if IO.File.Exists(candidate) then
                    candidate
                else
                    failwith
                        $"Cannot find implementation DLL for reference assembly %s{r.DllPath}, expected at %s{candidate}"
            else
                r.DllPath

        Reflection.Assembly.LoadFrom(dllPath)
        |> getTypes
        // Normalize type name
        |> Seq.tryFind (fun t -> t.FullName.Replace("+", ".") = r.TypeFullName)
        |> function
            | Some t ->
                $"Loaded %s{r.TypeFullName} from %s{IO.Path.GetRelativePath(cliArgs.RootDir, dllPath)}"
                |> Log.always

                t
            | None -> failwith $"Cannot find %s{r.TypeFullName} in %s{dllPath}"
