namespace Fable.Tests.Compiler.Util

open System
open System.Threading
open Microsoft.Extensions.Logging
open Fable
open Fable.Cli.Main
open Fable.Transforms.State
open Fable.Compiler.Util

module Compiler =

  type Result = LogEntry list
  module Result =
    let errors = List.filter (fun (m: LogEntry) -> m.Severity = Severity.Error)
    let warnings = List.filter (fun (m: LogEntry) -> m.Severity = Severity.Warning)
    let wasFailure = errors >> List.isEmpty >> not

  type Settings = {
    Opens: string list
  }
  module Settings =
    let standard = {
      Opens = [
        "System"
      ]
    }

  /// NOTE: NOT threadsafe
  ///       -> don't use `parallel`
  module Cached =
    type CachedProject(name: string, ?isWatch: bool, ?watchDelay: int, ?recompileAllFiles: bool, ?language: Language, ?verbosity: Verbosity) =
        let projDir = IO.Path.Join(__SOURCE_DIRECTORY__, "../" + name) |> Path.normalizeFullPath
        let projFile = IO.Path.Join(projDir, IO.Path.GetFileName name + ".fsproj") |> Path.normalizeFullPath
        let language = defaultArg language JavaScript

        let cliArgs =
            // The real CLI always defines these (Entry.fs), and code guarded by them is exactly where
            // Fable warnings - and the comments suppressing them - live.
            let compilerOptions =
                CompilerOptionsHelper.Make(
                    language = language,
                    fileExtension = File.defaultFileExt false language,
                    define = ["FABLE_COMPILER"; "FABLE_COMPILER_" + (string language).ToUpperInvariant()]
                )
            { CliArgs.ProjectFile = projFile
              FableLibraryPath = (if language = JavaScript then None else Some(IO.Path.Join(projDir, "library")))
              RootDir = projDir
              Configuration = "Debug"
              OutDir = None
              IsWatch = defaultArg isWatch false
              Precompile = false
              PrecompiledLib = None
              PrintAst = false
              SourceMaps = false
              SourceMapsRoot = None
              NoRestore = false
              NoCache = false
              NoGitignore = false
              NoParallelTypeCheck = false
              Exclude = ["Fable.Core"]
              Replace = Map.empty
              RunProcess = None
              CompilerOptions = compilerOptions
              Verbosity = defaultArg verbosity Verbosity.Normal }

        let state = State.Create(cliArgs, ?watchDelay = watchDelay, recompileAllFiles = defaultArg recompileAllFiles true)
        let mutable watchDependencies = Map.empty

        member _.ProjDir = projDir

        member _.WatchDependencies = watchDependencies

        member _.WriteFiles(files: (string * string) list) =
            for (fileName, content) in files do
                IO.File.WriteAllText(IO.Path.Join(projDir, fileName), content)

        member _.ReadOutput(fileName: string, ?extension: string) =
            let extension = defaultArg extension ".fs.js"
            let path = IO.Path.Join(projDir, IO.Path.ChangeExtension(fileName, extension))
            if IO.File.Exists path then
                // On Windows, a file that Fable is writing cannot be opened without FileShare.Write
                use stream =
                    new IO.FileStream(path, IO.FileMode.Open, IO.FileAccess.Read, IO.FileShare.ReadWrite ||| IO.FileShare.Delete)

                use reader = new IO.StreamReader(stream)
                reader.ReadToEnd()
            else
                ""

        /// Never returns: the watcher keeps the session alive until the process exits.
        member this.StartWatching(files: (string * string) list) =
            for (fileName, _) in files do
                let output = IO.Path.Join(projDir, fileName + ".js")
                if IO.File.Exists output then IO.File.Delete output

            this.WriteFiles files
            state |> startCompilationAsync |> Async.Ignore |> Async.Start

        member this.Compile(files: (string * string) list) =
            this.WriteFiles files

            let result =
                state
                |> startCompilationAsync
                |> Async.RunSynchronously

            match result with
            | Error(_msg, logs) -> Array.toList logs
            | Ok(newState, logs) ->
                watchDependencies <- newState.WatchDependencies
                Array.toList logs

    let private project = CachedProject("TestProject")
    let private projectWithSignature = CachedProject("TestProjectSignature")

    let projDir = project.ProjDir

    let private emptyLibrary = "module Library" + Environment.NewLine

    let private programFile settings source =
        let preamble =
          [
            yield! settings.Opens |> List.map (sprintf "open %s")

            yield Environment.NewLine
          ]
          |> String.concat Environment.NewLine

        preamble + source

    let compileWithLibrary settings (library: string) source =
        project.Compile [
          "Library.fs", library
          "Program.fs", programFile settings source
        ]

    let compile settings source = compileWithLibrary settings emptyLibrary source

    let compileWithSignedLibrary settings (signature: string) (library: string) source =
        projectWithSignature.Compile [
          "Library.fsi", signature
          "Library.fs", library
          "Program.fs", programFile settings source
        ]

    let private projectWithSignatureInWatchMode = CachedProject("TestProjectSignature", isWatch = true)

    let watchDependenciesWithSignedLibrary settings (signature: string) (library: string) source =
        let logs =
            projectWithSignatureInWatchMode.Compile [
              "Library.fsi", signature
              "Library.fs", library
              "Program.fs", programFile settings source
            ]

        let projDir = projectWithSignatureInWatchMode.ProjDir

        let dependencies =
            projectWithSignatureInWatchMode.WatchDependencies
            |> Map.toList
            |> List.map (fun (file, deps) ->
                IO.Path.GetRelativePath(projDir, file), deps |> Array.map (fun d -> IO.Path.GetRelativePath(projDir, d)) |> Array.toList
            )
            |> Map.ofList

        logs, dependencies

    let private watchedProject = CachedProject("TestProjectWatch", isWatch = true, watchDelay = 100, recompileAllFiles = false)

    let startWatchingSignedLibrary settings (signature: string) (library: string) source =
        watchedProject.StartWatching [
          "Library.fsi", signature
          "Library.fs", library
          "Program.fs", programFile settings source
        ]

    let rewriteWatchedLibrary (library: string) =
        watchedProject.WriteFiles [ "Library.fs", library ]

    let watchedOutput fileName = watchedProject.ReadOutput fileName

    let private lockedSourceProject = CachedProject("TestProjectLockedSource", isWatch = true, watchDelay = 100, recompileAllFiles = false)

    let lockedSourceFile = IO.Path.Join(lockedSourceProject.ProjDir, "Program.fs")

    let private lockedSourceWatch =
        lazy (lockedSourceProject.StartWatching [ "Program.fs", "module Program\n\nlet value = 0\n" ])

    let ensureWatchingLockedSource () = lockedSourceWatch.Force()

    let lockedSourceOutput () = lockedSourceProject.ReadOutput "Program.fs"

    let private lockedDirectivesProject = CachedProject("TestProjectLockedDirectives", isWatch = true, watchDelay = 100, recompileAllFiles = false)

    let lockedDirectivesFile (fileName: string) = IO.Path.Join(lockedDirectivesProject.ProjDir, fileName)

    let startWatchingLockedDirectives () = lockedDirectivesProject.StartWatching []

    let lockedDirectivesOutput () = lockedDirectivesProject.ReadOutput "Program.fs"

    let private lockedDependentProject = CachedProject("TestProjectLockedDependent", isWatch = true, watchDelay = 100, recompileAllFiles = false)

    let lockedDependentFile (fileName: string) = IO.Path.Join(lockedDependentProject.ProjDir, fileName)

    let startWatchingLockedDependent () = lockedDependentProject.StartWatching []

    let lockedDependentOutput () = lockedDependentProject.ReadOutput "Program.fs"

    let private lockedPendingProject = CachedProject("TestProjectLockedPending", isWatch = true, watchDelay = 100, recompileAllFiles = false)

    let lockedPendingFile (fileName: string) = IO.Path.Join(lockedPendingProject.ProjDir, fileName)

    let startWatchingLockedPending () = lockedPendingProject.StartWatching []

    let lockedPendingOutput (fileName: string) = lockedPendingProject.ReadOutput fileName

  type LogRecorder() =
    let messages = ResizeArray<string>()

    member _.Clear() = lock messages (fun () -> messages.Clear())

    member _.Messages = lock messages (fun () -> List.ofSeq messages)

    interface ILogger with
        member _.BeginScope _ = { new IDisposable with member _.Dispose() = () }
        member _.IsEnabled _ = true
        member _.Log(_, _, state, ex, formatter) =
            let message = formatter.Invoke(state, ex)
            lock messages (fun () -> messages.Add message)

  /// The session stays alive until the process exits
  type WatchSession(name: string, ?language: Language) =
    let language = defaultArg language JavaScript
    let recorder = LogRecorder()

    let project =
        Cached.CachedProject(
            "WatchSessions/" + name,
            isWatch = true,
            watchDelay = 100,
            recompileAllFiles = false,
            language = language,
            verbosity = Verbosity.Verbose
        )

    let extension = File.defaultFileExt false language

    member _.ProjectFile(sourceFiles: string list, ?properties: string) =
        let items = sourceFiles |> List.map (fun file -> $"""<Compile Include="{file}" />""") |> String.concat Environment.NewLine

        name + ".fsproj",
        $"""<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <OutputType>Exe</OutputType>
    <TargetFramework>net10.0</TargetFramework>
    <RollForward>Major</RollForward>
    {defaultArg properties ""}
  </PropertyGroup>
  <ItemGroup>
    {items}
  </ItemGroup>
  <ItemGroup>
    <ProjectReference Include="../../../../../src/Fable.Core/Fable.Core.fsproj" />
  </ItemGroup>
</Project>
"""

    member _.ProjDir = project.ProjDir

    member _.Clear() = recorder.Clear()

    member _.HasMessage(text: string) =
        recorder.Messages |> List.exists (fun message -> message.Contains text)

    member _.Errors = recorder.Messages |> List.filter (fun message -> message.Contains ": error " || message.Contains ") error ")

    /// Excludes the files that Fable only type checked
    member _.CompiledFiles =
        recorder.Messages
        |> List.filter (fun message -> message.StartsWith("Compiled ", StringComparison.Ordinal))
        |> List.map (fun message ->
            message.Substring(message.IndexOf(": ", StringComparison.Ordinal) + 2).Replace('\\', '/')
        )
        |> List.sort

    member _.Output(fileName: string) = project.ReadOutput(fileName, extension)

    member _.WaitFor(description: string, condition: unit -> bool) =
        let deadline = DateTime.UtcNow + TimeSpan.FromSeconds 30.0

        while not (condition ()) && DateTime.UtcNow < deadline do
            Thread.Sleep 20

        if not (condition ()) then
            let messages = String.concat Environment.NewLine recorder.Messages
            failwith $"Timed out waiting for {description}, messages:{Environment.NewLine}{messages}"

    member this.WaitForMessage(text: string) =
        this.WaitFor($"'{text}'", fun () -> this.HasMessage text)

    member _.Record(action: unit -> unit) =
        Log.setLogger Verbosity.Verbose recorder

        try
            action ()
        finally
            Log.setLogger Verbosity.Normal Abstractions.NullLogger.Instance

    member _.WriteFiles files = project.WriteFiles files

    member this.Start files =
        recorder.Clear()

        if IO.Directory.Exists project.ProjDir then
            IO.Directory.Delete(project.ProjDir, true)

        IO.Directory.CreateDirectory(IO.Path.Join(project.ProjDir, "library")) |> ignore
        project.StartWatching files
        this.WaitForMessage "Watching "

    member this.Edit files =
        recorder.Clear()
        project.WriteFiles files
        this.WaitForMessage "Watching "

  module Assert =
    open Util.Testing

    type private ExpectedMsg = ExpectedMsg of string
      with
        member this.Value =
          let (ExpectedMsg msg) = this
          msg

    let private expected = ExpectedMsg ""
    type ExpectedMsg with
      member e.Append (txt: string) =
        match e.Value with
        | "" ->
          if txt.Length >= 1 then
            (txt.[0] |> Char.ToUpperInvariant |> string)
            +
            txt.[1..]
          else
            ""
        | msg -> msg + " " + txt
        |> ExpectedMsg
      member e.Error = e.Append "Error"
      member e.Warning = e.Append "Warning"
      member e.Neither = e.Append "neither"
      member e.Nor = e.Append "nor"
      member e.Or = e.Append "or"
      member e.Anything = e.Append "anything"
      member e.With txt = e.Append (sprintf "with \"%s\"" txt)
      member e.Matching txt = e.Append (sprintf "matching \"%s\"" txt)
      member e.And = e.Append("and")
      member e.No = e.Append "no"
      member e.Single = e.Append "single"
      member e.All = e.Append "all"
      member e.Count (n: int) = e.Append (sprintf "%i" n)

    let private fail (ExpectedMsg expected) actual =
      equal (box expected) (box actual)
    let private orFail expected test (actual: Result) : Result =
      if not <| test actual then
        fail expected actual
      actual

    module private Test =
      module Is =
        let error (msg: LogEntry) = msg.Severity = Severity.Error
        let warning (msg: LogEntry) = msg.Severity = Severity.Warning
        let single = function | [_] -> true | _ -> false
        let zero = List.isEmpty
        let count n = List.length >> (=) n
      module All =
        let error = List.forall Is.error
        let warning = List.forall Is.warning
        let neither = List.isEmpty
      module Exists =
        let error = List.exists Is.error
        let warning = List.exists Is.warning
        let neither = List.isEmpty
        let either: Result -> bool = List.isEmpty >> not
        let errorOrWarning: Result -> bool = List.isEmpty >> not
        let matching = List.exists
        let withMsg (txt: string) = List.exists (fun m -> m.Message.Contains txt)
      module Code =
        let is (code: string) (msg: LogEntry) = msg.Code = Some code
      module Text =
        let contains (txt: string) msg = msg.Message.Contains(txt, StringComparison.InvariantCultureIgnoreCase)
        let isMatch (regex: System.Text.RegularExpressions.Regex) (msg: LogEntry) =
          regex.IsMatch msg.Message
    let private (>&>) a b = fun actual -> a actual && b actual

    module Is =
      /// Neither error nor warning
      let strictSuccess =
        Test.All.neither
        |> orFail expected.Neither.Error.Nor.Warning
      let error =
        Test.Exists.error
        |> orFail expected.Error
      let warning =
        Test.Exists.warning >&> (not << Test.Exists.error)
        |> orFail expected.Warning
      let errorOrWarning =
        Test.Exists.errorOrWarning
        |> orFail expected.Error.Or.Warning
      module No =
        let error =
          (not << Test.Exists.error)
          |> orFail expected.No.Error
        /// Same as `strictSuccess`
        let errorOrWarning =
          strictSuccess

      /// No error; Warning is allowed
      ///
      /// Same as `No.error`
      let success =
        No.error

      module Single =
        let error =
          Test.Is.single >&> Test.All.error
          |> orFail expected.Single.Error
        let warning =
          Test.Is.single >&> Test.All.warning
          |> orFail expected.Single.Warning
        let errorOrWarning =
          Test.Is.single
          |> orFail expected.Single.Error.Or.Warning

    module Are =
      let errorsOrWarnings n =
        Test.Is.count n
        |> orFail (expected.Count(n).Error.Or.Warning)
      let errors n =
        Test.Is.count n >&> Test.All.error
        |> orFail (expected.Count(n).Error)
      let warnings n =
        Test.Is.count n >&> Test.All.warning
        |> orFail (expected.Count(n).Warning)

    module All =
      let error =
        Test.All.error
        |> orFail expected.All.Error
      let warning =
        Test.All.warning
        |> orFail expected.All.Warning

    /// Assertions on the stable `FABLExxxx` codes rather than on message text: what a
    /// `// fable-disable` comment targets is the code, so that's what the tests must pin.
    module Code =
      let warning (code: string) =
        Test.Exists.matching (Test.Is.warning >&> Test.Code.is code)
        |> orFail (expected.Warning.With code)
      let noWarning (code: string) =
        (not << Test.Exists.matching (Test.Is.warning >&> Test.Code.is code))
        |> orFail (expected.No.Warning.With code)

    module Exists =
      let errorWith (txt: string) =
        Test.Exists.matching (Test.Is.error >&> Test.Text.contains txt)
        |> orFail (expected.Error.With txt)
      let warningWith (txt: string) =
        Test.Exists.matching (Test.Is.warning >&> Test.Text.contains txt)
        |> orFail (expected.Error.With txt)
      let errorOrWarningWith (txt: string) =
        Test.Exists.matching (Test.Text.contains txt)
        |> orFail (expected.Error.Or.Warning.With txt)

      open System.Text.RegularExpressions
      let errorMatching (regex: Regex) =
        Test.Exists.matching (Test.Is.error >&> Test.Text.isMatch regex)
        |> orFail (expected.Error.Matching (regex.ToString()))
      let warningMatching (regex: Regex) =
        Test.Exists.matching (Test.Is.warning >&> Test.Text.isMatch regex)
        |> orFail (expected.Warning.Matching (regex.ToString()))
      let errorOrWarningMatching (regex: Regex) =
        Test.Exists.matching (Test.Text.isMatch regex)
        |> orFail (expected.Error.Or.Warning.Matching (regex.ToString()))
