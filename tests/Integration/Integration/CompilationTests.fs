module Fable.Tests.CompilationTests

open System.IO
open System.Text.Json.Nodes
open System.Text.RegularExpressions
open Expecto
open Fable.Compiler.Util
open Fable.Compiler.ProjectCracker
open Fable.Transforms
open Fable.Transforms.State
open FSharp.Compiler.SourceCodeServices

let private data = Path.Combine(__SOURCE_DIRECTORY__, "data")

/// `fable precompile` writes each chunk of inline expressions twice: the compact copy the CLI
/// reads, and the browser copy fable-standalone reads. This asks four things of every chunk:
///
/// 1. it is there at all, so a writer that silently stopped is caught
/// 2. it decodes, through the very code fable-standalone runs in a browser - this is what catches
///    a type the codec has no coder for
/// 3. re-encoding what was decoded gives the file back, so reading it lost nothing
/// 4. every expression in it matches the one the CLI reads from the compact copy, so the two
///    cannot drift apart
///
/// This runs on .NET, so it covers the codec and its coders but not the JavaScript backend.
/// It relies on Thoth.Json being cross-platform and implemented "correctly".
///
/// The worker harness under src/fable-standalone/test/worker covers that side.
let private checkBrowserInlineExprs (precompiledDir: string) =
    let fableModulesDir = Path.Combine(precompiledDir, "fable_modules")
    let compact = PrecompiledInfoImpl.Load fableModulesDir :> Fable.Transforms.State.PrecompiledInfo

    let chunks =
        Seq.initInfinite id
        |> Seq.map (fun i -> PrecompiledInfoImpl.GetBrowserInlineExprsPath(fableModulesDir, i))
        |> Seq.takeWhile File.Exists
        |> Seq.toList

    // 1. written at all
    Expect.isNonEmpty chunks "Expected precompile to write a browser copy of the inline expressions"

    for path in chunks do
        let json = File.ReadAllText path

        // 2. readable by the browser codec
        match Fable.BrowserInlineExprs.fromString json with
        | Error error -> failtestf "Cannot read %s: %s" path error
        | Ok exprs ->
            Expect.isNonEmpty exprs $"No inline expression in {path}"

            // 3. nothing lost on the way in
            Expect.equal (Fable.BrowserInlineExprs.toString exprs) json $"Reading {path} back lost something"

            // 4. the same expressions the CLI reads
            for name, expr in exprs do
                match compact.TryGetInlineExpr name with
                | None -> failtestf "%s is in %s but not in the compact copy" name path
                | Some fromCompact ->
                    Expect.equal
                        (Fable.BrowserInlineExprs.toString [| name, expr |])
                        (Fable.BrowserInlineExprs.toString [| name, fromCompact |])
                        $"%s{name} differs between the two copies"

let private precompiledBaseTest name fixture shouldCompile =
    testCaseAsync
        name
        (async {
            let testCaseDir = Path.Combine(__SOURCE_DIRECTORY__, "precompiledBases", fixture)
            let libraryProject = Path.Combine(testCaseDir, "library", "library.fsproj")
            let project = Path.Combine(testCaseDir, fixture + ".fsproj")
            let tempDir = Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
            let precompiledDir = Path.Combine(tempDir, "precompiled")

            try
                let precompileExitCode =
                    Fable.Cli.Entry.main [| "precompile"; libraryProject; "--outDir"; precompiledDir; "--noCache" |]

                Expect.equal precompileExitCode 0 "Expected precompile exit code to be 0"

                let exitCode =
                    Fable.Cli.Entry.main
                        [|
                            project
                            "--cwd"
                            testCaseDir
                            "--outDir"
                            Path.Combine(tempDir, "out")
                            "--exclude"
                            "Fable.Core"
                            "--noCache"
                            "--precompiledLib"
                            precompiledDir
                        |]

                if shouldCompile then
                    Expect.equal exitCode 0 "Expected the compilation to succeed"
                else
                    Expect.notEqual exitCode 0 "Expected the compilation to fail"
            finally
                if Directory.Exists tempDir then
                    Directory.Delete(tempDir, true)
        })

/// Compiles the last file of `project` like a host that has its own fable-library (fable-standalone does this),
/// and gives the import paths that the printer hands to the writer.
let private hostImportPaths (project: string) (outDir: string) (precompiledDir: string) (fableLibDir: string) =
    let cliArgs =
        {
            CliArgs.ProjectFile = Fable.Path.normalizeFullPath project
            FableLibraryPath = None
            RootDir = Path.GetDirectoryName project |> Fable.Path.normalizeFullPath
            Configuration = "Debug"
            OutDir = Some outDir
            IsWatch = false
            Precompile = false
            PrecompiledLib = Some precompiledDir
            PrintAst = false
            SourceMaps = false
            SourceMapsRoot = None
            NoRestore = false
            NoCache = true
            NoGitignore = false
            NoParallelTypeCheck = false
            Exclude = [ "Fable.Core" ]
            Replace = Map.empty
            RunProcess = None
            CompilerOptions = Fable.CompilerOptionsHelper.Make()
            Verbosity = Fable.Verbosity.Silent
        }

    let crackerResponse =
        CrackerOptions(cliArgs, false)
        |> getFullProjectOpts (Fable.Compiler.MSBuildCrackerResolver())

    let _, sourceReader =
        crackerResponse.ProjectOptions.SourceFiles
        |> Array.map Fable.Compiler.File
        |> Fable.Compiler.File.MakeSourceReader

    let checker = InteractiveChecker.Create(crackerResponse.ProjectOptions)

    async {
        let! typeCheckResult =
            Fable.Compiler.CodeServices.typeCheckProject sourceReader checker cliArgs crackerResponse

        let fableProject =
            Project.From(
                cliArgs.ProjectFile,
                crackerResponse.ProjectOptions,
                typeCheckResult.ProjectCheckResults.AssemblyContents.ImplementationFiles,
                typeCheckResult.Assemblies,
                (fun _ _ -> ()),
                ?precompiledInfo = (crackerResponse.PrecompiledInfo |> Option.map (fun info -> info :> PrecompiledInfo))
            )

        let com: Fable.Compiler =
            CompilerImpl(
                Array.last crackerResponse.ProjectOptions.SourceFiles,
                fableProject,
                cliArgs.CompilerOptions,
                fableLibDir,
                crackerResponse.OutputType
            )

        let importPaths = ResizeArray()

        let writer =
            { new Printer.Writer with
                member _.Write(_) = async.Return()

                member _.MakeImportPath(path) =
                    importPaths.Add path
                    path

                member _.AddSourceMapping(_, _, _, _, _, _) = ()
                member _.AddLog(_, _, _) = ()
                member _.Dispose() = ()
            }

        do!
            FSharp2Fable.Compiler.transformFile com
            |> FableTransforms.transformFile com
            |> Fable2Babel.Compiler.transformFile com
            |> BabelPrinter.run writer

        return List.sort (List.ofSeq importPaths)
    }

let private precompiledInlineTest =
    testCaseAsync
        "An inlined precompiled member imports fable-library from the library directory of the compilation"
        (async {
            let testCaseDir = Path.Combine(__SOURCE_DIRECTORY__, "precompiledInline")
            let libraryProject = Path.Combine(testCaseDir, "library", "library.fsproj")
            let project = Path.Combine(testCaseDir, "precompiledInline.fsproj")
            let tempDir = Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
            let precompiledDir = Path.Combine(tempDir, "precompiled")

            try
                let precompileExitCode =
                    Fable.Cli.Entry.main [| "precompile"; libraryProject; "--outDir"; precompiledDir; "--noCache" |]

                Expect.equal precompileExitCode 0 "Expected precompile exit code to be 0"

                let! importPaths = hostImportPaths project (Path.Combine(tempDir, "out")) precompiledDir "fable-library-js"

                Expect.equal
                    importPaths
                    [ "fable-library-js/Int32.js"; "fable-library-js/List.js"; "fable-library-js/Types.js" ]
                    "Expected every import to come from the library directory of the compilation"
            finally
                if Directory.Exists tempDir then
                    Directory.Delete(tempDir, true)
        })

let private precompiledInfoTest =
    testCaseAsync
        "precompiled_info.json gives no out path to a file without output and lists the packages"
        (async {
            let testCaseDir = Path.Combine(__SOURCE_DIRECTORY__, "precompiledInfo")
            let libraryProject = Path.Combine(testCaseDir, "library", "library.fsproj")
            let project = Path.Combine(testCaseDir, "precompiledInfo.fsproj")
            let tempDir = Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
            let precompiledDir = Path.Combine(tempDir, "precompiled")
            let fableModulesDir = Path.Combine(precompiledDir, "fable_modules")
            let chainedDir = Path.Combine(tempDir, "chained")
            let staleOutput = Path.Combine(precompiledDir, "Inline.js")

            try
                Directory.CreateDirectory precompiledDir |> ignore
                File.WriteAllText(staleOutput, "export const stale = 1;")

                let precompileExitCode =
                    Fable.Cli.Entry.main [| "precompile"; libraryProject; "--outDir"; precompiledDir; "--noCache" |]

                Expect.equal precompileExitCode 0 "Expected precompile exit code to be 0"

                let infoPath = PrecompiledInfoImpl.GetPath fableModulesDir
                let json = JsonNode.Parse(File.ReadAllText infoPath).AsObject()

                let outPaths =
                    json["Files"].AsObject()
                    |> Seq.map (fun file ->
                        let outPath =
                            match file.Value["OutPath"] with
                            | null -> None
                            | outPath ->
                                let case = outPath.AsArray()
                                Expect.equal (case[0].GetValue<string>()) "Some" "An out path is a Some case"
                                Some(case[1].GetValue<string>())

                        Path.GetFileName file.Key, outPath
                    )
                    |> Map

                Expect.equal outPaths["Types.fs"] None "A file with only types has no out path"
                Expect.isTrue (File.Exists staleOutput) "The output of an earlier run is at the out path of Inline.fs"
                Expect.equal outPaths["Inline.fs"] None "A file with only inline members has no out path"
                Expect.isSome outPaths["Library.fs"] "A file with output has an out path"

                for KeyValue(file, outPath) in outPaths do
                    outPath
                    |> Option.iter (fun outPath ->
                        Expect.isTrue (File.Exists(Path.Combine(precompiledDir, outPath))) $"Out path of {file} exists"
                    )

                let packages =
                    json["Packages"].AsArray()
                    |> Seq.map (fun package ->
                        package["PackageId"].GetValue<string>(), package["Version"].GetValue<string>()
                    )
                    |> Seq.toList

                Expect.equal packages [ "Fable.Promise", "3.2.0" ] "Packages lists the compiled packages"

                let info = PrecompiledInfoImpl.Load fableModulesDir

                Expect.equal
                    info.Packages
                    [|
                        {
                            PackageId = "Fable.Promise"
                            Version = "3.2.0"
                        }
                    |]
                    "Packages is read back"

                let exitCode =
                    Fable.Cli.Entry.main
                        [|
                            project
                            "--cwd"
                            testCaseDir
                            "--outDir"
                            Path.Combine(tempDir, "out")
                            "--exclude"
                            "Fable.Core"
                            "--noCache"
                            "--precompiledLib"
                            precompiledDir
                        |]

                Expect.equal exitCode 0 "Expected the compilation with the precompiled library to succeed"

                let chainedExitCode =
                    Fable.Cli.Entry.main
                        [|
                            "precompile"
                            project
                            "--cwd"
                            testCaseDir
                            "--outDir"
                            chainedDir
                            "--exclude"
                            "Fable.Core"
                            "--noCache"
                            "--precompiledLib"
                            precompiledDir
                        |]

                Expect.equal chainedExitCode 0 "Expected the precompile with the precompiled library to succeed"

                let chainedInfo =
                    PrecompiledInfoImpl.Load(Path.Combine(chainedDir, "fable_modules"))

                Expect.equal
                    (chainedInfo.Files.Keys |> Seq.map Path.GetFileName |> Seq.toList)
                    [ "App.fs" ]
                    "The files of the precompiled library are not compiled again"

                Expect.isEmpty chainedInfo.Packages "Packages does not list the packages of the precompiled library"
            finally
                if Directory.Exists tempDir then
                    Directory.Delete(tempDir, true)
        })

let private precompileNoSkipTest
    name
    (firstCommand: string list)
    (between: (string list -> string list -> int) -> string -> unit)
    (secondArgs: string list)
    =
    testCase name
    <| fun () ->
        let tempDir = Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
        let project = Path.Combine(tempDir, "Test.fsproj")
        let outDir = Path.Combine(tempDir, "out")
        let fableModulesDir = Path.Combine(outDir, "fable_modules")

        let run (command: string list) (args: string list) =
            Fable.Cli.Entry.main [| yield! command; project; "--cwd"; tempDir; "--outDir"; outDir; yield! args |]

        try
            Directory.CreateDirectory tempDir |> ignore

            File.WriteAllText(
                project,
                """<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <TargetFramework>net10.0</TargetFramework>
    <RollForward>Major</RollForward>
  </PropertyGroup>
  <ItemGroup>
    <Compile Include="Main.fs" />
  </ItemGroup>
</Project>
"""
            )

            File.WriteAllText(Path.Combine(tempDir, "Main.fs"), "module Main\n\nlet value = 1\n")

            Expect.equal (run firstCommand []) 0 "Expected the first compilation to succeed"
            between run fableModulesDir
            Expect.equal (run [ "precompile" ] secondArgs) 0 "Expected the precompile to succeed"

            Expect.isTrue (File.Exists(PrecompiledInfoImpl.GetDllPath fableModulesDir)) "The assembly is written"
            Expect.isTrue (File.Exists(PrecompiledInfoImpl.GetPath fableModulesDir)) "The precompiled info is written"

            Expect.equal
                (PrecompiledInfoImpl.Load fableModulesDir).CompilerOptions.OptimizeFSharpAst
                (List.contains "--optimize" secondArgs)
                "The precompiled info has the options of the precompile"
        finally
            if Directory.Exists tempDir then
                Directory.Delete(tempDir, true)

let private precompileNoSkipTests =
    testList
        "Precompile writes the assembly and the info when the compiled files are up-to-date"
        [
            precompileNoSkipTest "after a compilation into the same directory" [] (fun _ _ -> ()) []

            precompileNoSkipTest
                "after the precompiled info was deleted"
                [ "precompile" ]
                (fun _ fableModulesDir -> File.Delete(PrecompiledInfoImpl.GetPath fableModulesDir))
                []

            precompileNoSkipTest
                "after the assembly was deleted"
                [ "precompile" ]
                (fun _ fableModulesDir -> File.Delete(PrecompiledInfoImpl.GetDllPath fableModulesDir))
                []

            precompileNoSkipTest
                "after a compilation with other options"
                [ "precompile" ]
                (fun run _ -> Expect.equal (run [] [ "--optimize" ]) 0 "Expected the compilation to succeed")
                [ "--optimize" ]
        ]

let private precompiledVersionTest =
    testCaseAsync
        "A precompiled library from another Fable version gives the version message"
        (async {
            let tempDir = Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
            let precompiledDir = Path.Combine(tempDir, "precompiled")
            let fableModulesDir = Path.Combine(precompiledDir, "fable_modules")
            let project = Path.Combine(tempDir, "Test.fsproj")

            try
                Directory.CreateDirectory fableModulesDir |> ignore

                File.WriteAllText(
                    project,
                    """<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <TargetFramework>net10.0</TargetFramework>
    <RollForward>Major</RollForward>
  </PropertyGroup>
  <ItemGroup>
    <Compile Include="Main.fs" />
  </ItemGroup>
</Project>
"""
                )

                File.WriteAllText(Path.Combine(tempDir, "Main.fs"), "module Main\n\nlet value = 1\n")

                // The earlier format: OutPath is a string
                File.WriteAllText(
                    PrecompiledInfoImpl.GetPath fableModulesDir,
                    """{"CompilerVersion":"0.0.0","CompilerOptions":{"TypedArrays":true,"ClampByteArrays":false,"Language":["JavaScript"],"Define":["FABLE_COMPILER"],"DebugMode":false,"OptimizeFSharpAst":false,"Verbosity":["Normal"],"FileExtension":".js","TriggeredByDependency":false,"NoReflection":false,"JsTemporal":false},"FableLibDir":"/lib/fable_modules/fable-library-js.0.0.0","Files":{"/lib/Library.fs":{"RootModule":"Library","OutPath":"/lib/Library.js"}},"InlineExprHeaders":[]}"""
                )

                let startInfo =
                    System.Diagnostics.ProcessStartInfo(
                        "dotnet",
                        RedirectStandardOutput = true,
                        RedirectStandardError = true,
                        UseShellExecute = false
                    )

                [
                    Path.Combine(System.AppContext.BaseDirectory, "fable.dll")
                    project
                    "--cwd"
                    tempDir
                    "--outDir"
                    Path.Combine(tempDir, "out")
                    "--noCache"
                    "--precompiledLib"
                    precompiledDir
                ]
                |> List.iter startInfo.ArgumentList.Add

                use fable = System.Diagnostics.Process.Start startInfo
                let! ct = Async.CancellationToken
                let stdout = fable.StandardOutput.ReadToEndAsync ct
                let stderr = fable.StandardError.ReadToEndAsync ct
                do! fable.WaitForExitAsync ct |> Async.AwaitTask
                let output = stdout.Result + stderr.Result

                Expect.notEqual fable.ExitCode 0 "Expected the compilation to fail"

                Expect.stringContains
                    output
                    $"Library was precompiled using Fable v0.0.0 but you're using v{Fable.Literals.VERSION}. Please use same version."
                    "Expected the version message"
            finally
                if Directory.Exists tempDir then
                    Directory.Delete(tempDir, true)
        })

let private precompiledParentFableLibTest =
    testCaseAsync
        "A precompiled library with a fable-library path that starts with ../ gives imports of that directory"
        (async {
            let testCaseDir = Path.Combine(__SOURCE_DIRECTORY__, "precompiledInline")
            let tempDir = Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
            let libraryDir = Path.Combine(tempDir, "MyLib")
            let appDir = Path.Combine(tempDir, "App")
            let sharedLibDir = Path.Combine(tempDir, "shared-lib")
            let precompiledDir = Path.Combine(libraryDir, "out")
            let outDir = Path.Combine(appDir, "out")

            try
                Directory.CreateDirectory libraryDir |> ignore
                Directory.CreateDirectory appDir |> ignore

                for file in
                    [
                        "Library.fs"
                        "sub/Nested.fs"
                        "sub/deep/Deep.fs"
                        "other/Other.fs"
                        "library.fsproj"
                    ] do
                    let target = Path.Combine(libraryDir, file)
                    Directory.CreateDirectory(Path.GetDirectoryName target) |> ignore
                    File.Copy(Path.Combine(testCaseDir, "library", file), target)

                File.Copy(Path.Combine(testCaseDir, "App.fs"), Path.Combine(appDir, "App.fs"))

                File.WriteAllText(
                    Path.Combine(appDir, "App.fsproj"),
                    File
                        .ReadAllText(Path.Combine(testCaseDir, "precompiledInline.fsproj"))
                        .Replace("library/library.fsproj", "../MyLib/library.fsproj")
                )

                let fableLibrary =
                    Path.GetFullPath(Path.Combine(__SOURCE_DIRECTORY__, "../../../temp/fable-library-js"))

                for file in Directory.GetFiles(fableLibrary, "*.js", SearchOption.AllDirectories) do
                    let target = Path.Combine(sharedLibDir, Path.GetRelativePath(fableLibrary, file))
                    Directory.CreateDirectory(Path.GetDirectoryName target) |> ignore
                    File.Copy(file, target)

                let precompileExitCode =
                    Fable.Cli.Entry.main
                        [|
                            "precompile"
                            Path.Combine(libraryDir, "library.fsproj")
                            "--outDir"
                            precompiledDir
                            "--fableLib"
                            "../shared-lib"
                            "--noCache"
                        |]

                Expect.equal precompileExitCode 0 "Expected precompile exit code to be 0"

                let json =
                    Path.Combine(precompiledDir, "fable_modules")
                    |> PrecompiledInfoImpl.GetPath
                    |> File.ReadAllText
                    |> JsonNode.Parse

                Expect.equal
                    (json["FableLibDir"].GetValue<string>())
                    "../../shared-lib"
                    "The fable-library directory is relative to the output directory"

                let exitCode =
                    Fable.Cli.Entry.main
                        [|
                            Path.Combine(appDir, "App.fsproj")
                            "--cwd"
                            appDir
                            "--outDir"
                            outDir
                            "--exclude"
                            "Fable.Core"
                            "--noCache"
                            "--precompiledLib"
                            precompiledDir
                        |]

                Expect.equal exitCode 0 "Expected the compilation with the precompiled library to succeed"

                let imports =
                    Regex.Matches(File.ReadAllText(Path.Combine(outDir, "App.js")), @"from ""([^""]+)""")
                    |> Seq.map (fun m -> Path.GetFullPath(Path.Combine(outDir, m.Groups[1].Value)))
                    |> Seq.toList

                Expect.isNonEmpty imports "App.js has imports"

                for import in imports do
                    Expect.stringStarts import (Path.GetFullPath sharedLibDir) "The import is in the fable-library"
                    Expect.isTrue (File.Exists import) $"The imported file {import} exists"
            finally
                if Directory.Exists tempDir then
                    Directory.Delete(tempDir, true)
        })

/// Precompiles the library of the precompiledInfo fixture, then moves the output to another directory
let private precompileAndMove (tempDir: string) =
    let testCaseDir = Path.Combine(__SOURCE_DIRECTORY__, "precompiledInfo")
    let libraryProject = Path.Combine(testCaseDir, "library", "library.fsproj")
    let precompiledDir = Path.Combine(tempDir, "precompiled")
    let movedDir = Path.Combine(tempDir, "moved", "lib")

    let precompileExitCode =
        Fable.Cli.Entry.main [| "precompile"; libraryProject; "--outDir"; precompiledDir; "--noCache" |]

    Expect.equal precompileExitCode 0 "Expected precompile exit code to be 0"

    Directory.CreateDirectory(Path.GetDirectoryName movedDir) |> ignore
    Directory.Move(precompiledDir, movedDir)

    let consumerArgs =
        [
            Path.Combine(testCaseDir, "precompiledInfo.fsproj")
            "--cwd"
            testCaseDir
            "--outDir"
            Path.Combine(tempDir, "out")
            "--exclude"
            "Fable.Core"
            "--noCache"
            "--precompiledLib"
            movedDir
        ]

    movedDir, consumerArgs

let private precompiledMovedTest =
    testCaseAsync
        "A precompiled library that was moved is imported from its new location"
        (async {
            let tempDir = Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())

            try
                let movedDir, consumerArgs = precompileAndMove tempDir
                let outDir = Path.Combine(tempDir, "out")

                let json =
                    Path.Combine(movedDir, "fable_modules")
                    |> PrecompiledInfoImpl.GetPath
                    |> File.ReadAllText
                    |> JsonNode.Parse

                let outPaths =
                    json["Files"].AsObject()
                    |> Seq.choose (fun file ->
                        match file.Value["OutPath"] with
                        | null -> None
                        | outPath -> Some(Path.GetFileName file.Key, outPath.AsArray().[1].GetValue<string>())
                    )
                    |> Map

                Expect.equal outPaths["Library.fs"] "./Library.js" "An out path is relative to the output directory"

                Expect.equal
                    outPaths["Promise.fs"]
                    "./fable_modules/Fable.Promise.3.2.0/Promise.fs.js"
                    "The out path of a package file is relative to the output directory"

                Expect.equal
                    (json["FableLibDir"].GetValue<string>())
                    $"./fable_modules/fable-library-js.{Fable.Literals.VERSION}"
                    "The fable-library directory is relative to the output directory"

                let exitCode = Fable.Cli.Entry.main (List.toArray consumerArgs)

                Expect.equal exitCode 0 "Expected the compilation with the moved library to succeed"

                let imports =
                    Regex.Matches(File.ReadAllText(Path.Combine(outDir, "App.js")), @"from ""([^""]+)""")
                    |> Seq.map (fun m -> Path.GetFullPath(Path.Combine(outDir, m.Groups[1].Value)))
                    |> Seq.toList

                Expect.isNonEmpty imports "App.js has imports"

                for import in imports do
                    Expect.stringStarts import (Path.GetFullPath movedDir) "The import is in the moved directory"
                    Expect.isTrue (File.Exists import) $"The imported file {import} exists"
            finally
                if Directory.Exists tempDir then
                    Directory.Delete(tempDir, true)
        })

let private precompiledMissingOutputTest =
    testCaseAsync
        "A precompiled library with a missing output file gives an error"
        (async {
            let tempDir = Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())

            try
                let movedDir, consumerArgs = precompileAndMove tempDir
                let missingFile = Path.Combine(movedDir, "Library.js")
                File.Delete missingFile

                let startInfo =
                    System.Diagnostics.ProcessStartInfo(
                        "dotnet",
                        RedirectStandardOutput = true,
                        RedirectStandardError = true,
                        UseShellExecute = false
                    )

                Path.Combine(System.AppContext.BaseDirectory, "fable.dll") :: consumerArgs
                |> List.iter startInfo.ArgumentList.Add

                use fable = System.Diagnostics.Process.Start startInfo
                let! ct = Async.CancellationToken
                let stdout = fable.StandardOutput.ReadToEndAsync ct
                let stderr = fable.StandardError.ReadToEndAsync ct
                do! fable.WaitForExitAsync ct |> Async.AwaitTask
                let output = stdout.Result + stderr.Result

                Expect.notEqual fable.ExitCode 0 "Expected the compilation to fail"

                Expect.stringContains
                    output
                    "Cannot find these files of the precompiled library"
                    "Expected the missing file message"

                Expect.stringContains
                    output
                    (Fable.Path.normalizeFullPath missingFile)
                    "Expected the message to name the missing file"
            finally
                if Directory.Exists tempDir then
                    Directory.Delete(tempDir, true)
        })

let private runFable (args: string list) =
    async {
        let startInfo =
            System.Diagnostics.ProcessStartInfo(
                "dotnet",
                RedirectStandardOutput = true,
                RedirectStandardError = true,
                UseShellExecute = false
            )

        Path.Combine(System.AppContext.BaseDirectory, "fable.dll") :: args
        |> List.iter startInfo.ArgumentList.Add

        use fable = System.Diagnostics.Process.Start startInfo
        let! ct = Async.CancellationToken
        let stdout = fable.StandardOutput.ReadToEndAsync ct
        let stderr = fable.StandardError.ReadToEndAsync ct
        do! fable.WaitForExitAsync ct |> Async.AwaitTask
        return fable.ExitCode, stdout.Result + stderr.Result
    }

let private writeMinimalProject (dir: string) =
    let project = Path.Combine(dir, "Test.fsproj")
    Directory.CreateDirectory dir |> ignore

    File.WriteAllText(
        project,
        """<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup>
    <TargetFramework>net10.0</TargetFramework>
    <RollForward>Major</RollForward>
  </PropertyGroup>
  <ItemGroup>
    <Compile Include="Main.fs" />
  </ItemGroup>
</Project>
"""
    )

    File.WriteAllText(Path.Combine(dir, "Main.fs"), "module Main\n\nlet value = 1\n")
    project

let private precompiledReferencesTest =
    testCaseAsync
        "precompiled_info.json lists the assemblies that are not compiled and has a copy of them"
        (async {
            let testCaseDir = Path.Combine(__SOURCE_DIRECTORY__, "precompiledReferences")
            let libraryProject = Path.Combine(testCaseDir, "library", "library.fsproj")
            let project = Path.Combine(testCaseDir, "precompiledReferences.fsproj")
            let tempDir = Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
            let precompiledDir = Path.Combine(tempDir, "precompiled")
            let fableModulesDir = Path.Combine(precompiledDir, "fable_modules")
            let chainedDir = Path.Combine(tempDir, "chained")
            let localDir = Path.Combine(tempDir, "local")
            let localOutDir = Path.Combine(tempDir, "localOut")
            let infoPath = PrecompiledInfoImpl.GetPath fableModulesDir

            let toJson (node: JsonNode) =
                match node with
                | null -> "null"
                | node -> node.ToJsonString()

            let readReferences (infoPath: string) =
                match JsonNode.Parse(File.ReadAllText infoPath).["References"] with
                | null -> failtest "precompiled_info.json has no References"
                | references ->
                    references.AsArray()
                    |> Seq.map (fun reference ->
                        Expect.equal
                            (reference.AsObject() |> Seq.map (fun property -> property.Key) |> Seq.toList)
                            [ "Name"; "Path"; "PackageId"; "Version" ]
                            "A reference has these properties"

                        reference["Name"].GetValue<string>(),
                        reference["Path"].GetValue<string>(),
                        toJson reference["PackageId"],
                        toJson reference["Version"]
                    )
                    |> Seq.toList

            let expected =
                [
                    "Browser.Blob", "Fable.Browser.Blob", "1.1.4"
                    "Browser.Dom", "Fable.Browser.Dom", "2.4.4"
                    "Browser.Event", "Fable.Browser.Event", "1.4.4"
                    "Browser.Gamepad", "Fable.Browser.Gamepad", "1.0.3"
                    "Browser.WebStorage", "Fable.Browser.WebStorage", "1.0.4"
                ]
                |> List.map (fun (name, packageId, version) ->
                    name,
                    $"./fable_modules/references/{name}.dll",
                    $"""["Some","{packageId}"]""",
                    $"""["Some","{version}"]"""
                )

            try
                let precompileArgs = [| "precompile"; libraryProject; "--outDir"; precompiledDir |]

                Expect.equal (Fable.Cli.Entry.main precompileArgs) 0 "Expected precompile exit code to be 0"

                let references = readReferences infoPath

                Expect.equal
                    references
                    expected
                    "References lists the assemblies that are not compiled, not in fable-metadata and not plugins"

                for _, path, _, _ in references do
                    Expect.isTrue (File.Exists(Path.Combine(precompiledDir, path))) $"The copy {path} exists"

                let marker = Path.Combine(fableModulesDir, "marker.txt")
                File.WriteAllText(marker, "")
                File.Delete infoPath
                Directory.Delete(Path.Combine(fableModulesDir, "references"), true)

                Expect.equal (Fable.Cli.Entry.main precompileArgs) 0 "Expected the second precompile exit code to be 0"
                Expect.isTrue (File.Exists marker) "The second precompile uses the project cache"
                Expect.equal (readReferences infoPath) expected "A precompile with the project cache has the same list"

                for _, path, _, _ in references do
                    Expect.isTrue (File.Exists(Path.Combine(precompiledDir, path))) $"The copy {path} exists again"

                let chainedExitCode =
                    Fable.Cli.Entry.main
                        [|
                            "precompile"
                            project
                            "--cwd"
                            testCaseDir
                            "--outDir"
                            chainedDir
                            "--noCache"
                            "--precompiledLib"
                            precompiledDir
                        |]

                Expect.equal chainedExitCode 0 "Expected the precompile with the precompiled library to succeed"

                Expect.equal
                    (Path.Combine(chainedDir, "fable_modules")
                     |> PrecompiledInfoImpl.GetPath
                     |> readReferences)
                    expected
                    "References has the assemblies of the precompiled library and not its Fable.Precompiled.dll"

                let localProject = writeMinimalProject localDir
                let localDll = Path.Combine(localDir, "lib", "a", "Browser.Gamepad.dll")
                Directory.CreateDirectory(Path.GetDirectoryName localDll) |> ignore
                File.Copy(Path.Combine(fableModulesDir, "references", "Browser.Gamepad.dll"), localDll)

                File.WriteAllText(
                    Path.Combine(localDir, "my.nuspec"),
                    """<package><metadata><id>My.Project</id><version>1.0.0</version></metadata></package>"""
                )

                File.WriteAllText(
                    localProject,
                    File
                        .ReadAllText(localProject)
                        .Replace(
                            """<Compile Include="Main.fs" />""",
                            """<Compile Include="Main.fs" />
    <Reference Include="Browser.Gamepad">
      <HintPath>lib/a/Browser.Gamepad.dll</HintPath>
    </Reference>"""
                        )
                )

                let localArgs = [ "precompile"; localProject; "--cwd"; localDir; "--outDir"; localOutDir ]

                let localInfoPath =
                    Path.Combine(localOutDir, "fable_modules") |> PrecompiledInfoImpl.GetPath

                let! localExitCode, _ = runFable localArgs

                Expect.equal localExitCode 0 "Expected the precompile with the assembly that is not from NuGet to succeed"

                Expect.equal
                    (readReferences localInfoPath)
                    [ "Browser.Gamepad", "./fable_modules/references/Browser.Gamepad.dll", "null", "null" ]
                    "An assembly that is not from a NuGet package has no PackageId and no Version"

                File.Delete localDll
                File.AppendAllText(Path.Combine(localDir, "Main.fs"), "\nlet other = 2\n")

                let! missingExitCode, missingOutput = runFable localArgs

                Expect.equal missingExitCode 0 "Expected the precompile with the missing assembly to succeed"
                Expect.equal (readReferences localInfoPath) [] "References does not list a missing assembly"

                Expect.stringContains
                    missingOutput
                    (Fable.Path.normalizeFullPath localDll)
                    "Expected a warning that names the missing assembly"
            finally
                if Directory.Exists tempDir then
                    Directory.Delete(tempDir, true)
        })

let private precompiledLanguageTest (precompiledLanguage: string) (lang: string) (expectedMessage: string) =
    testCaseAsync
        $"A library precompiled for %s{precompiledLanguage} gives the language message with --lang %s{lang}"
        (async {
            let tempDir = Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
            let precompiledDir = Path.Combine(tempDir, "precompiled")
            let fableModulesDir = Path.Combine(precompiledDir, "fable_modules")

            try
                let project = writeMinimalProject tempDir
                Directory.CreateDirectory fableModulesDir |> ignore

                File.WriteAllText(
                    PrecompiledInfoImpl.GetPath fableModulesDir,
                    $"""{{"CompilerVersion":"{Fable.Literals.VERSION}","CompilerOptions":{{"TypedArrays":true,"ClampByteArrays":false,"Language":["{precompiledLanguage}"],"Define":["FABLE_COMPILER"],"DebugMode":false,"OptimizeFSharpAst":false,"Verbosity":["Normal"],"FileExtension":".js","TriggeredByDependency":false,"NoReflection":false,"JsTemporal":false}},"FableLibDir":"/lib/fable_modules/fable-library","Files":{{}},"InlineExprHeaders":[],"Packages":[],"References":[]}}"""
                )

                let! exitCode, output =
                    runFable
                        [
                            project
                            "--cwd"
                            tempDir
                            "--lang"
                            lang
                            "--outDir"
                            Path.Combine(tempDir, "out")
                            "--noCache"
                            "--precompiledLib"
                            precompiledDir
                        ]

                Expect.notEqual exitCode 0 "Expected the compilation to fail"
                Expect.stringContains output expectedMessage "Expected the language message"
            finally
                if Directory.Exists tempDir then
                    Directory.Delete(tempDir, true)
        })

let private runPrecompile (tempDir: string) (lang: string) =
    runFable
        [
            "precompile"
            writeMinimalProject tempDir
            "--cwd"
            tempDir
            "--lang"
            lang
            "--outDir"
            Path.Combine(tempDir, "out")
            "--fableLib"
            "fable_library"
            "--noCache"
        ]

let private precompileWarningTest (lang: string) (outputFile: string) (expectedMessage: string) =
    testCaseAsync
        $"fable precompile --lang %s{lang} gives the outDir warning"
        (async {
            let tempDir = Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())

            try
                let! exitCode, output = runPrecompile tempDir lang

                Expect.equal exitCode 0 $"Expected the precompilation to succeed: %s{output}"
                Expect.stringContains output expectedMessage "Expected the outDir warning"

                Expect.isTrue (File.Exists(Path.Combine(tempDir, "out", outputFile))) "Expected the compiled file"

                Expect.isTrue
                    (File.Exists(PrecompiledInfoImpl.GetPath(Path.Combine(tempDir, "out", "fable_modules"))))
                    "Expected the precompiled info"
            finally
                if Directory.Exists tempDir then
                    Directory.Delete(tempDir, true)
        })

let private precompileErrorTest (lang: string) (expectedMessage: string) =
    testCaseAsync
        $"fable precompile --lang %s{lang} gives the language message"
        (async {
            let tempDir = Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())

            try
                let! exitCode, output = runPrecompile tempDir lang

                Expect.notEqual exitCode 0 "Expected the precompilation to fail"
                Expect.stringContains output expectedMessage "Expected the language message"
            finally
                if Directory.Exists tempDir then
                    Directory.Delete(tempDir, true)
        })

let tests =
    Directory.EnumerateDirectories(data)
    |> Seq.map (fun testCaseDir -> //
        // Compiler.CheckNulls is process-wide, so a project that sets it must not compile next to another one
        let sequenceIfCheckNulls test =
            let enablesCheckNulls =
                Directory.GetFileSystemEntries(testCaseDir, "*.fsproj")
                |> Array.exists (fun project -> File.ReadAllText(project).Contains("<Nullable>enable</Nullable>"))

            if enablesCheckNulls then
                testSequenced test
            else
                test

        sequenceIfCheckNulls
        <| testCaseAsync
            testCaseDir
            (async {
                let project =
                    match Directory.GetFileSystemEntries(testCaseDir, "*.fsproj") with
                    | [| project |] -> project
                    | [||] -> Path.Combine(testCaseDir, "main.fsx")
                    | projects -> failwith $"Expected one project in {testCaseDir}, found {projects.Length}"
                // clean up old actual files
                for f in Directory.GetFileSystemEntries(testCaseDir, "*.actual") do
                    File.Delete f

                let libraryDir = Path.Combine(testCaseDir, "library")
                let precompiledDir = Path.Combine(testCaseDir, "precompiled")

                let precompiledLibArgs =
                    // If we have a library folder, it means we want to use Fable precompiledLib feature for the test
                    if Directory.Exists libraryDir then
                        let libraryProject =
                            Directory.GetFileSystemEntries(libraryDir, "*.fsproj") |> Seq.exactlyOne

                        if Directory.Exists precompiledDir then
                            Directory.Delete(precompiledDir, true)

                        let exitCode =
                            Fable.Cli.Entry.main
                                [| "precompile"; libraryProject; "--outDir"; precompiledDir; "--noCache" |]

                        Expect.equal exitCode 0 "Expected precompile exit code to be 0"
                        checkBrowserInlineExprs precompiledDir
                        [| "--precompiledLib"; precompiledDir |]
                    else
                        [||]

                let outputArgs =
                    if Directory.GetFileSystemEntries(testCaseDir, "*.ts.expected") |> Array.isEmpty then
                        [| "-e"; ".jsx.actual" |]
                    else
                        [| "--lang"; "ts"; "-e"; ".ts.actual" |]

                // Compile project
                let exitCode =
                    Array.concat
                        [
                            [| project; "--cwd"; $"'%s{testCaseDir}'" |]
                            outputArgs
                            [| "--exclude"; "Fable.Core" |]
                            precompiledLibArgs
                        ]
                    |> Fable.Cli.Entry.main

                Expect.equal exitCode 0 "Expected exit code to be 0"

                let normalize content =
                    Regex.Replace(content, @"(/fable-library-(?:js|ts))[^/]+", "$1")
                    |> fun c -> Regex.Replace(c, @"[^""]*/precompiled/", "precompiled/")
                    // On Windows, .NET and Fable give a `CallerFilePath` with `\` separators
                    |> fun c -> if System.OperatingSystem.IsWindows() then c.Replace(@"\\", "/") else c
                    |> _.ReplaceLineEndings()
                    |> _.Trim()

                for expected in Directory.GetFileSystemEntries(testCaseDir, "*.expected") do
                    let actual = Path.ChangeExtension(expected, ".actual")
                    Expect.isTrue (File.Exists actual) $"No actual file was produced for {expected}"
                    let expectedContent = File.ReadAllText expected |> normalize
                    let actualContent = File.ReadAllText actual |> normalize
                    Expect.equal actualContent expectedContent "The expected content differs from the actual content"

                return ()
            }))

    |> Seq.toList
    |> List.append
        [
            precompiledBaseTest "Inheriting a precompiled class with a self identifier is an error" "selfBase" false
            precompiledBaseTest "Inheriting a precompiled class with a static let binding compiles" "staticInit" true
            precompiledInlineTest
            precompiledVersionTest
            precompiledInfoTest
            precompiledReferencesTest
            precompileNoSkipTests
            precompiledParentFableLibTest
            precompiledMovedTest
            precompiledMissingOutputTest
            precompiledLanguageTest
                "JavaScript"
                "python"
                "Library was precompiled for JavaScript but you're compiling to Python. Precompile it again with --lang python."
            precompiledLanguageTest
                "JavaScript"
                "rust"
                "Library was precompiled for JavaScript but you're compiling to Rust. Fable does not support precompiled libraries for Rust yet."
            precompiledLanguageTest
                "JavaScript"
                "beam"
                "Library was precompiled for JavaScript but you're compiling to Beam. Fable does not support precompiled libraries for Beam yet."
            precompiledLanguageTest
                "JavaScript"
                "typescript"
                "Library was precompiled for JavaScript but you're compiling to TypeScript. Precompile it again with --lang typescript."
            precompiledLanguageTest
                "TypeScript"
                "javascript"
                "Library was precompiled for TypeScript but you're compiling to JavaScript. Precompile it again with --lang javascript."
            precompileWarningTest
                "python"
                "main.py"
                "A Python consumer imports a precompiled library from its own --outDir. Make sure that the --outDir of this precompilation is the directory of the library in the --outDir of the consumer."
            precompileErrorTest "rust" "Fable does not support precompiled libraries for Rust yet."
            precompileErrorTest "beam" "Fable does not support precompiled libraries for Beam yet."
        ]
    |> testList "Compilation"
