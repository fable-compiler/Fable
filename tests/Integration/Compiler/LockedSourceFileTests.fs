module Fable.Tests.Compiler.LockedSourceFile

open System
open System.Diagnostics
open System.IO
open System.Threading
open Expecto
open FSharp.Compiler.CodeAnalysis
open Microsoft.Extensions.Logging
open Fable
open Fable.Cli.Main
open Fable.Compiler.ProjectCracker
open Fable.Compiler.Util
open Fable.Tests.Compiler.Util
open Util.Testing

let private source = "module Library\n"

let private withSourceFile (test: string -> unit) =
    let dir = Directory.CreateTempSubdirectory("fable-locked-source-").FullName

    try
        let path = Path.Combine(dir, "Library.fs")
        File.WriteAllText(path, source)
        test path
    finally
        Directory.Delete(dir, true)

let private lockFile (path: string) =
    new FileStream(path, FileMode.Open, FileAccess.ReadWrite, FileShare.None)

let private releaseAfter (delayMs: int) (fileLock: FileStream) =
    let thread =
        Thread(fun () ->
            Thread.Sleep delayMs
            fileLock.Dispose()
        )

    thread.Start()
    thread

let private skipUnlessChmodBlocksReads (path: string) =
    if OperatingSystem.IsWindows() then
        skiptest "Unix file modes are not available on Windows"

    IO.File.SetUnixFileMode(path, UnixFileMode.None)

    let blocked =
        try
            IO.File.ReadAllText path |> ignore
            false
        with :? UnauthorizedAccessException ->
            true

    if not blocked then
        IO.File.SetUnixFileMode(path, UnixFileMode.UserRead ||| UnixFileMode.UserWrite)
        skiptest "This user can read a file with mode 000"

let private restoreModeAfter (delayMs: int) (path: string) =
    let thread =
        Thread(fun () ->
            Thread.Sleep delayMs
            IO.File.SetUnixFileMode(path, UnixFileMode.UserRead ||| UnixFileMode.UserWrite)
        )

    thread.Start()
    thread

let private projectCracked (files: string array) =
    let cliArgs: CliArgs =
        {
            ProjectFile = "Test.fsproj"
            FableLibraryPath = None
            RootDir = IO.Path.GetTempPath()
            Configuration = "Debug"
            OutDir = None
            IsWatch = true
            Precompile = false
            PrecompiledLib = None
            PrintAst = false
            SourceMaps = false
            SourceMapsRoot = None
            NoRestore = false
            NoCache = false
            NoGitignore = false
            NoParallelTypeCheck = false
            Exclude = []
            Replace = Map.empty
            RunProcess = None
            CompilerOptions = CompilerOptionsHelper.Make()
            Verbosity = Verbosity.Normal
        }

    let response: CrackerResponse =
        {
            FableLibDir = ""
            FableModulesDir = ""
            References = []
            ProjectOptions =
                {
                    ProjectFileName = "Test.fsproj"
                    ProjectId = None
                    SourceFiles = files
                    OtherOptions = [||]
                    ReferencedProjects = [||]
                    IsIncompleteTypeCheckEnvironment = false
                    UseScriptResolutionRules = false
                    LoadTime = DateTime.UtcNow
                    UnresolvedReferences = None
                    OriginalLoadReferences = []
                    Stamp = None
                }
            OutputType = OutputType.Library
            TargetFramework = None
            PrecompiledInfo = None
            CanReuseCompiledFiles = false
            TreatWarningsAsErrors = false
            Packages = [||]
            DllReferences = [||]
        }

    ProjectCracked(cliArgs, response, files |> Array.map Fable.Compiler.File)

let private program (value: int) = $"module Program\n\nlet value = {value}\n"

let private waitForValue (value: int) =
    let expected = $"value = {value}"
    let deadline = DateTime.UtcNow + TimeSpan.FromSeconds 30.0
    let mutable output = Compiler.Cached.lockedSourceOutput ()

    while not (output.Contains expected) && DateTime.UtcNow < deadline do
        Thread.Sleep 100
        output <- Compiler.Cached.lockedSourceOutput ()

    if not (output.Contains expected) then
        failwith $"Timed out waiting for '{expected}' in Program.fs.js, last content:\n{output}"

let private library =
    "module Library\n\nopen System.Globalization\n\nlet inline startsWithA (s: string) =\n    s.StartsWith(\"a\", true, CultureInfo.InvariantCulture)\n"

let private programWithLibraryWarning (value: int) =
    program value + "\nLibrary.startsWithA \"abc\" |> ignore\n"

let private libraryWithOverloads =
    "module Library\n\nopen System.Globalization\n\ntype L =\n    static member inline Check(s: string) =\n        s.StartsWith(\"a\", true, CultureInfo.InvariantCulture)\n\n    static member inline Check(i: int) = i > 0\n"

let private dependency (value: string) = $"module A\n\nlet value = {value}\n"

let private inlineDependency (value: string) = $"module A\n\nlet inline value () = {value}\n"

let private dependentProgram =
    "module Program\n\nlet value = Library.L.Check(A.value ())\nlet triggered = Fable.Core.Compiler.triggeredByDependency\n"

let private dependent (extra: string) = $"module B\n\nlet value = Library.L.Check A.value\n{extra}"

let private typedProgram = "module Program\n\nlet value: int = A.value\n"

type private RecordingLogger() =
    let messages = Collections.Concurrent.ConcurrentQueue<string>()

    member _.Count(text: string) =
        messages |> Seq.filter (fun message -> message.Contains text) |> Seq.length

    /// A failed cycle logs its own "Watching" after the failure, so a second one comes from a later cycle
    member _.CountAfterLast(last: string, text: string) =
        let messages = Seq.toArray messages
        let start = messages |> Array.tryFindIndexBack (fun message -> message.Contains last) |> Option.defaultValue -1
        messages[start + 1 ..] |> Seq.filter (fun message -> message.Contains text) |> Seq.length

    interface ILogger with
        member _.BeginScope<'TState>(_state: 'TState) : IDisposable = null
        member _.IsEnabled(_logLevel: LogLevel) = true

        member _.Log<'TState>(_logLevel: LogLevel, _eventId: EventId, state: 'TState, ex: exn, formatter: Func<'TState, exn, string>) =
            messages.Enqueue(formatter.Invoke(state, ex))

let private waitFor (what: string) (condition: unit -> bool) =
    let deadline = DateTime.UtcNow + TimeSpan.FromSeconds 30.0

    while not (condition ()) && DateTime.UtcNow < deadline do
        Thread.Sleep 100

    if not (condition ()) then
        failwith $"Timed out waiting for {what}"

let tests =
  testList "Locked source file" [
    testCase "ReadSource waits for a short lock to be released" <| fun _ ->
      withSourceFile <| fun path ->
        let release = lockFile path |> releaseAfter 100
        let _, text = Fable.Compiler.File(path).ReadSource()
        release.Join()
        text.Value |> equal source

    testCase "ReadSource waits for a short lock when the hash is already cached" <| fun _ ->
      withSourceFile <| fun path ->
        let file = Fable.Compiler.File(path)
        file.ReadSource() |> ignore
        let release = lockFile path |> releaseAfter 500
        let _, text = file.ReadSource()
        let value = text.Value
        release.Join()
        value |> equal source

    testCase "ReadSource waits for a short permission denial" <| fun _ ->
      withSourceFile <| fun path ->
        skipUnlessChmodBlocksReads path
        let restore = restoreModeAfter 500 path

        try
            let _, text = Fable.Compiler.File(path).ReadSource()
            text.Value |> equal source
        finally
            restore.Join()

    testCase "ReadSource retries before raising when the lock outlasts the retries" <| fun _ ->
      withSourceFile <| fun path ->
        use _fileLock = lockFile path
        let stopwatch = Stopwatch.StartNew()

        let ex =
            Expect.throwsC
                (fun () -> Fable.Compiler.File(path).ReadSource() |> ignore)
                id

        stopwatch.Stop()
        Expect.isTrue (ex :? IOException) $"Expected an IOException, got {ex}"
        Expect.stringContains ex.Message path "The error names the locked file"
        Expect.isGreaterThanOrEqual stopwatch.ElapsedMilliseconds 1500L "The read retries before giving up"

    testCase "DirectiveDiagnostics reports a locked file to its handler and still checks the others" <| fun _ ->
      withSourceFile <| fun path ->
        let other = IO.Path.Combine(IO.Path.GetDirectoryName path, "Other.fs")
        IO.File.WriteAllText(other, "module Other\n// fable-disable-next-line\nlet x = 1\n")
        use _fileLock = lockFile path

        let onUnreadFile (file: string) (_: exn) = Fable.Transforms.State.LogEntry.MakeError("unread", fileName = file)
        let logs = (projectCracked [| path; other |]).DirectiveDiagnostics([ path; other ], onUnreadFile)

        logs |> Array.map _.FileName |> equal [| Some path; Some other |]
        equal "unread" logs[0].Message
        equal Severity.Warning logs[1].Severity

    testCase "DirectiveDiagnostics raises for a locked file without a handler" <| fun _ ->
      withSourceFile <| fun path ->
        use _fileLock = lockFile path
        Expect.throws (fun () -> (projectCracked [| path |]).DirectiveDiagnostics [ path ] |> ignore) "A build without watch fails"

    testCase "Watch compiles a file again when its lock outlasts the read retries" <| fun _ ->
      let logger = RecordingLogger()
      let retries () = logger.Count "Fable will try again to read this file"
      Log.setLogger Verbosity.Normal logger

      try
          Compiler.Cached.ensureWatchingLockedSource ()
          IO.File.WriteAllText(Compiler.Cached.lockedSourceFile, program 1)
          waitForValue 1

          let fileLock = lockFile Compiler.Cached.lockedSourceFile
          let bytes = Text.Encoding.UTF8.GetBytes(program 2)
          fileLock.SetLength 0L
          fileLock.Write(bytes, 0, bytes.Length)
          fileLock.Flush()

          // No file event comes while the lock is held, so only the retry timer can read the file a second time
          waitFor "a second failed read" (fun () -> retries () >= 2)
          fileLock.Dispose()
          waitForValue 2

          IO.File.WriteAllText(Compiler.Cached.lockedSourceFile, program 3)
          waitForValue 3
      finally
          Log.setLogger Verbosity.Normal Abstractions.NullLogger.Instance

    testCase "Watch does not parse the project again on each retry" <| fun _ ->
      let projectFile =
          IO.Path.Combine(IO.Path.GetDirectoryName Compiler.Cached.lockedSourceFile, "TestProjectLockedSource.fsproj")

      let logger = RecordingLogger()
      let retries () = logger.Count "Fable will try again to read this file"
      let parsing () = logger.Count "Parsing "
      Log.setLogger Verbosity.Normal logger

      try
          Compiler.Cached.ensureWatchingLockedSource ()
          IO.File.WriteAllText(Compiler.Cached.lockedSourceFile, program 10)
          waitForValue 10

          let fileLock = lockFile Compiler.Cached.lockedSourceFile
          let bytes = Text.Encoding.UTF8.GetBytes(program 4)
          fileLock.SetLength 0L
          fileLock.Write(bytes, 0, bytes.Length)
          fileLock.Flush()
          IO.File.WriteAllText(projectFile, IO.File.ReadAllText projectFile)
          waitFor "the project to be parsed again" (fun () -> parsing () > 0)
          waitFor "a first retry" (fun () -> retries () > 1)

          let parsingBefore = parsing ()
          let retriesBefore = retries ()
          waitFor "two more retries" (fun () -> retries () > retriesBefore + 1)
          equal parsingBefore (parsing ())
          fileLock.Dispose()
          waitForValue 4
      finally
          Log.setLogger Verbosity.Normal Abstractions.NullLogger.Instance

    testCase "Watch drops the retry of a cycle that a newer change replaced" <| fun _ ->
      let logger = RecordingLogger()
      let retries () = logger.Count "Fable will try again to read this file"
      Log.setLogger Verbosity.Verbose logger

      try
          Compiler.Cached.ensureWatchingLockedSource ()
          IO.File.WriteAllText(Compiler.Cached.lockedSourceFile, program 11)
          waitForValue 11

          let retriesBefore = retries ()
          let fileLock = lockFile Compiler.Cached.lockedSourceFile
          let bytes = Text.Encoding.UTF8.GetBytes(program 5)
          fileLock.SetLength 0L
          fileLock.Write(bytes, 0, bytes.Length)
          fileLock.Flush()
          waitFor "a failed read" (fun () -> retries () > retriesBefore)

          // The new change starts a cycle before the 500 ms retry of the failed one is due
          fileLock.Dispose()
          IO.File.WriteAllText(Compiler.Cached.lockedSourceFile, program 6)
          waitForValue 6
          Thread.Sleep 1500

          // A cycle started by a file event logs its changes first; a retry runs without changes
          equal 1 (logger.CountAfterLast("Changes:", "Watching"))
      finally
          Log.setLogger Verbosity.Normal Abstractions.NullLogger.Instance

    testCase "Watch compiles a file again when its fable-disable directives cannot be read" <| fun _ ->
      let libraryFile = Compiler.Cached.lockedDirectivesFile "Library.fs"
      let programFile = Compiler.Cached.lockedDirectivesFile "Program.fs"
      let hasValue (value: int) () = Compiler.Cached.lockedDirectivesOutput().Contains $"value = {value}"
      let logger = RecordingLogger()
      let retries () = logger.Count "Fable will try again to read this file"
      Log.setLogger Verbosity.Normal logger

      try
          IO.File.WriteAllText(libraryFile, library)
          IO.File.WriteAllText(programFile, program 1)

          // The first cycle has to fail: when it succeeds, it reads the directives of Library.fs.
          use programLock = lockFile programFile
          Compiler.Cached.startWatchingLockedDirectives ()
          waitFor "the first cycle to fail" (fun () -> retries () > 0)
          programLock.Dispose()
          waitFor "value = 1 in Program.fs.js" (hasValue 1)

          let retriesBefore = retries ()
          use libraryLock = lockFile libraryFile
          IO.File.WriteAllText(programFile, programWithLibraryWarning 2)
          waitFor "Fable to try again to read Library.fs" (fun () -> retries () > retriesBefore)
          libraryLock.Dispose()
          waitFor "value = 2 in Program.fs.js" (hasValue 2)

          // Program.fs is compiled again because it inlines Library.twice, but only the directive check reads it.
          let unusedDirectives () = logger.Count "doesn't suppress anything"
          IO.File.WriteAllText(libraryFile, library + "\nlet inline twice (x: int) = x * 2\n")
          IO.File.WriteAllText(programFile, "module Program\n\nlet value = Library.twice 2\n// fable-disable-next-line\nlet unused = 0\n")
          waitFor "the unused directive warning" (fun () -> unusedDirectives () > 0)
          waitFor "the inline twice in Program.fs.js" (fun () -> Compiler.Cached.lockedDirectivesOutput().Contains "unused")

          let retriesBefore = retries ()
          let unusedBefore = unusedDirectives ()
          use programLock = lockFile programFile
          IO.File.WriteAllText(libraryFile, library + "\nlet inline twice (x: int) = x * 3\n")
          waitFor "Fable to try again to read Program.fs" (fun () -> retries () > retriesBefore)
          programLock.Dispose()
          waitFor "the unused directive warning again" (fun () -> unusedDirectives () > unusedBefore)
      finally
          Log.setLogger Verbosity.Normal Abstractions.NullLogger.Instance

    testCase "Watch compiles a dependent file again when its fable-disable directives cannot be read" <| fun _ ->
      let libraryFile = Compiler.Cached.lockedDependentFile "Library.fs"
      let dependencyFile = Compiler.Cached.lockedDependentFile "A.fs"
      let programFile = Compiler.Cached.lockedDependentFile "Program.fs"
      let hasOutput (text: string) () = Compiler.Cached.lockedDependentOutput().Contains text
      let logger = RecordingLogger()
      let retries () = logger.Count "Fable will try again to read this file"
      Log.setLogger Verbosity.Normal logger

      try
          IO.File.WriteAllText(libraryFile, libraryWithOverloads)
          IO.File.WriteAllText(dependencyFile, inlineDependency "1")
          IO.File.WriteAllText(programFile, dependentProgram)

          // The first cycle has to fail: when it succeeds, it reads the directives of Library.fs.
          use programLock = lockFile programFile
          Compiler.Cached.startWatchingLockedDependent ()
          waitFor "the first cycle to fail" (fun () -> retries () > 0)
          programLock.Dispose()
          waitFor "the int overload in Program.fs.js" (hasOutput "> 0")

          let retriesBefore = retries ()
          use libraryLock = lockFile libraryFile
          IO.File.WriteAllText(dependencyFile, inlineDependency "\"abc\"")
          waitFor "Fable to try again to read Library.fs" (fun () -> retries () > retriesBefore)
          libraryLock.Dispose()
          waitFor "the string overload in Program.fs.js" (hasOutput "startsWith")
          waitFor "a cycle to finish after the last read failure" (fun () -> logger.CountAfterLast("Fable will try again", "Watching") >= 2)
          // Program.fs inlines A.value: compiled again after the retry, it is still triggered by the change in A.fs
          Expect.stringContains (Compiler.Cached.lockedDependentOutput ()) "triggered = true" "Program.fs is triggered by A.fs"
      finally
          Log.setLogger Verbosity.Normal Abstractions.NullLogger.Instance

    testCase "Watch keeps a file with an F# error pending when another file cannot be read" <| fun _ ->
      let libraryFile = Compiler.Cached.lockedPendingFile "Library.fs"
      let dependencyFile = Compiler.Cached.lockedPendingFile "A.fs"
      let dependentFile = Compiler.Cached.lockedPendingFile "B.fs"
      let programFile = Compiler.Cached.lockedPendingFile "Program.fs"
      let unfinished = Compiler.Cached.lockedPendingFile "fable_modules/compilation_unfinished"
      let hasOutput (text: string) () = Compiler.Cached.lockedPendingOutput("B.fs").Contains text
      let logger = RecordingLogger()
      let retries () = logger.Count "Fable will try again to read this file"
      let typeErrors () = logger.Count "error FSHARP"
      Log.setLogger Verbosity.Normal logger

      try
          IO.File.WriteAllText(libraryFile, libraryWithOverloads)
          IO.File.WriteAllText(dependencyFile, dependency "1")
          IO.File.WriteAllText(dependentFile, dependent "")
          IO.File.WriteAllText(programFile, typedProgram)

          // The first cycle has to fail: when it succeeds, it reads the directives of Library.fs.
          use programLock = lockFile programFile
          Compiler.Cached.startWatchingLockedPending ()
          waitFor "the first cycle to fail" (fun () -> retries () > 0)
          programLock.Dispose()
          waitFor "the first compilation to finish" (fun () -> not (IO.File.Exists unfinished))

          let retriesBefore = retries ()
          use libraryLock = lockFile libraryFile
          IO.File.WriteAllText(dependencyFile, dependency "\"abc\"")
          waitFor "Fable to try again to read Library.fs" (fun () -> retries () > retriesBefore)
          libraryLock.Dispose()
          waitFor "the string overload in B.fs.js" (hasOutput "startsWith")

          let typeErrorsBefore = typeErrors ()
          IO.File.WriteAllText(dependentFile, dependent "\nlet other = 2\n")
          waitFor "the change in B.fs.js" (hasOutput "other")
          waitFor "the F# error in Program.fs to be shown again" (fun () -> typeErrors () > typeErrorsBefore)
          Expect.isTrue (IO.File.Exists unfinished) "The compilation is still unfinished"
      finally
          Log.setLogger Verbosity.Normal Abstractions.NullLogger.Instance
  ]
