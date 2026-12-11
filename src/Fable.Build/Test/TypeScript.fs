module Build.Test.TypeScript

open Build.FableLibrary
open System.IO
open Build.Utils
open BlackFox.CommandLine
open SimpleExec
open Fake.IO

let private projectDir = Path.Resolve("tests", "TypeScript")
let private fableDest = Path.Resolve("temp", "tests", "TypeScript")
let private tscDest = Path.Resolve("temp", "tests", "TypeScriptCompiled")

let handle (args: string list) =
    let forceFableLibrary = args |> List.contains "--force-fable-library"
    let isWatch = args |> List.contains "--watch"
    let skipDotnetTests = args |> List.contains "--skip-dotnet-tests"
    let noDotnet = skipDotnetTests || args |> List.contains "--no-dotnet"

    BuildFableLibraryTypeScript().Run(forceFableLibrary)

    Directory.clean fableDest
    Directory.clean tscDest

    Shell.copyFile fableDest (projectDir </> "tsconfig.json")

    let tscArgs = $"tsc --outDir {tscDest}"

    let testArgs =
        "--test-reporter spec --test-timeout 20000 --test temp/tests/TypeScript/Main.js"

    let fableArgs =
        CmdLine.concat
            [
                CmdLine.empty
                |> CmdLine.appendRaw projectDir
                |> CmdLine.appendPrefix "--outDir" fableDest
                |> CmdLine.appendPrefix "--lang" "typescript"
                |> CmdLine.appendPrefix "--exclude" "Fable.Core"
                // JavaScript tests use the default typed arrays, so cover the other mode here
                |> CmdLine.appendPrefix "--typedArrays" "false"
                |> CmdLine.appendRaw "--noCache"

                // Let Fable handle the TypeScript invocation
                if isWatch then
                    CmdLine.empty
                    |> CmdLine.appendRaw "--watch"
                    |> CmdLine.appendRaw "--runWatch"
                    |> CmdLine.appendRaw $"npx {tscArgs}"
            ]

    let nodemonArgs =
        CmdLine.empty
        |> CmdLine.appendRaw "nodemon"
        |> CmdLine.appendPrefix "-e" "js"
        |> CmdLine.appendPrefix "--watch" tscDest
        // Avoid polluting the logs when a lot of files change at once
        |> CmdLine.appendPrefix "--delay" "1s"
        |> CmdLine.appendRaw "--exec"
        |> CmdLine.appendRaw "\"node"
        |> CmdLine.appendRaw testArgs
        |> CmdLine.appendRaw "\""
        |> CmdLine.toString

    if isWatch then
        Async.Parallel
            [
                if not noDotnet then
                    Command.RunAsync("dotnet", "watch test -c Release", workingDirectory = projectDir)
                    |> Async.AwaitTask

                Command.WatchFableAsync(fableArgs, workingDirectory = fableDest)
                |> Async.AwaitTask

                Command.RunAsync("npx", nodemonArgs, workingDirectory = tscDest)
                |> Async.AwaitTask
            ]
        |> Async.RunSynchronously
        |> ignore
    else
        if skipDotnetTests then
            printfn "Skipping .NET test execution (--skip-dotnet-tests specified)"
        else
            Command.Run("dotnet", "test -c Release", workingDirectory = projectDir)

        Command.Fable(fableArgs, workingDirectory = fableDest)

        Command.Run("npx", tscArgs, workingDirectory = fableDest)

        Command.Run("node", testArgs, workingDirectory = tscDest)
