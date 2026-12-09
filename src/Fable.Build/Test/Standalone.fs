module Build.Test.Standalone

open Build.FableLibrary
open System.IO
open System
open BlackFox.CommandLine
open Build.Utils
open Build
open SimpleExec

let private mainTestProject =
    Path.Resolve("tests", "Js", "Main", "Fable.Tests.fsproj")

let private testArgs = "--test-reporter spec --test-timeout 20000 --test Main.js"

let private fableCompilerJsDir = Path.Resolve("src", "fable-compiler-js", "src")

let private precompiledLibraryProject =
    Path.Resolve("tests", "Integration", "Integration", "precompiledInline", "library", "library.fsproj")

let private precompileLibrary () =
    let precompiledDir = Path.Resolve("temp", "tests", "StandalonePrecompiled")

    Command.Fable(
        CmdLine.appendRaw "precompile"
        >> CmdLine.appendRaw precompiledLibraryProject
        >> CmdLine.appendPrefix "--outDir" precompiledDir
        >> CmdLine.appendRaw "--noCache"
    )

    precompiledDir

let private compileStandalone () =
    Build.Standalone.compile ()

    Command.Fable(
        CmdLine.appendPrefix "--exclude" "Fable.Core"
        >> CmdLine.appendPrefix "--define" "LOCAL_TEST"
        >> CmdLine.appendRaw "--noCache",
        workingDirectory = fableCompilerJsDir
    )

let private runMainTests () =
    let fableCompilerJsEntry = Path.Combine(fableCompilerJsDir, "app.fs.js")
    let standaloneBuildDest = Path.Resolve("temp", "tests", "Standalone")

    // Make sure the projects are restored
    // Otherwise, on a first VM run dependencies can be missing
    Command.Run("dotnet", $"restore {mainTestProject}")

    Command.Run(
        "node",
        CmdLine.empty
        |> CmdLine.appendRaw fableCompilerJsEntry
        |> CmdLine.appendRaw mainTestProject
        |> CmdLine.appendRaw standaloneBuildDest
        |> CmdLine.toString,
        workingDirectory = fableCompilerJsDir
    )

    Command.Run("node", testArgs, workingDirectory = standaloneBuildDest)

let handleStandaloneFast () =
    compileStandalone ()
    runMainTests ()

let handle (args: string list) =
    let minify = args |> List.contains "--no-minify" |> not

    Command.Run("npm", "install", workingDirectory = Workspace.ProjectDir.fable_standalone)

    BuildFableLibraryJavaScript().Run()
    compileStandalone ()

    [ async { runMainTests () }; async { Build.Standalone.bundle minify } ]
    |> Async.Parallel
    |> Async.RunSynchronously
    |> ignore

    // The worker is only reachable through the bundles in dist, so they have to be built first
    WorkerJs.handle args
    let precompiledDir = precompileLibrary ()

    Command.Run(
        "node",
        "--test --test-reporter spec --test-timeout 600000 test/worker/*.test.mjs",
        workingDirectory = Workspace.ProjectDir.fable_standalone,
        configureEnvironment = (fun env -> env["FABLE_WORKER_PRECOMPILED"] <- precompiledDir)
    )
