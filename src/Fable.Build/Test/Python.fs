module Build.Test.Python

open Build.FableLibrary
open System.IO
open Build.Utils
open BlackFox.CommandLine
open SimpleExec

let private buildDir = Path.Resolve("temp", "tests", "Python")
let private sourceDir = Path.Resolve("tests", "Python")

let handle (args: string list) =
    let forceFableLibrary = args |> List.contains "--force-fable-library"
    let skipFableLibraryCore = args |> List.contains "--skip-fable-library-core"
    let isWatch = args |> List.contains "--watch"
    let skipDotnetTests = args |> List.contains "--skip-dotnet-tests"
    let noDotnet = skipDotnetTests || args |> List.contains "--no-dotnet"
    let compileOnly = args |> List.contains "--compile-only"
    let runTyping = args |> List.contains "--type-check"
    let runFormat = args |> List.contains "--format"

    BuildFableLibraryPython(skipCore = (skipFableLibraryCore || forceFableLibrary)).Run(forceFableLibrary)

    Directory.clean buildDir

    // Native runtime tests use controlled timers and real threads alongside generated F# regressions.
    for testFile in Directory.GetFiles(sourceDir, "test_*.py") do
        File.Copy(testFile, Path.Combine(buildDir, Path.GetFileName(testFile)), overwrite = true)

    Command.Run("uv", "sync")

    // uv sync removes packages missing from uv.lock, including fable-library
    BuildFableLibraryPython.InstallInRootVenv(forceCore = forceFableLibrary)

    let fableArgs =
        CmdLine.concat
            [
                CmdLine.empty
                |> CmdLine.appendRaw sourceDir
                |> CmdLine.appendPrefix "--outDir" buildDir
                |> CmdLine.appendPrefix "--lang" "python"
                |> CmdLine.appendPrefix "--exclude" "Fable.Core"
                |> CmdLine.appendRaw "--noCache"

                if isWatch then
                    let ruffCmd =
                        if runFormat then
                            $"uv run ruff check --select I,F401 --fix {buildDir} && uv run ruff format {buildDir} && "
                        else
                            ""

                    CmdLine.empty
                    |> CmdLine.appendRaw "--watch"
                    |> CmdLine.appendRaw "--runWatch"
                    |> CmdLine.appendRaw $"{ruffCmd}uv run pytest {buildDir} -x"
            ]

    if isWatch then
        Async.Parallel
            [
                if not noDotnet then
                    Command.RunAsync("dotnet", "watch test -c Release", workingDirectory = sourceDir)
                    |> Async.AwaitTask

                Command.WatchFableAsync(fableArgs, workingDirectory = buildDir)
                |> Async.AwaitTask
            ]
        |> Async.RunSynchronously
        |> ignore
    else

        // Test against .NET
        if compileOnly then
            printfn "Skipping .NET test execution (--compile-only specified)"
        elif skipDotnetTests then
            printfn "Skipping .NET test execution (--skip-dotnet-tests specified)"
        else
            Command.Run("dotnet", "test -c Release", workingDirectory = sourceDir)

        // Test against Python
        Command.Fable(fableArgs, workingDirectory = buildDir)

        if runFormat then
            // Run Ruff linter checking import sorting and fix any issues, and remove unused imports
            Command.Run("uv", $"run ruff check --select I,F401 --fix {buildDir}")
            // Run Ruff formatter on all generated files
            Command.Run("uv", $"run ruff format {buildDir}")

        // Run pytest
        if compileOnly then
            printfn "Skipping Python test execution (--compile-only specified)"
        else
            Command.Run("uv", $"run pytest {buildDir} -x")

        // Count the number of typing errors (so we can keep an eye on them)
        if runTyping then
            printfn "Running type checking ..."

            let output =
                let struct (output, _) =
                    Command.ReadAsync(
                        "uv",
                        "run pyright .",
                        workingDirectory = buildDir,
                        handleExitCode = fun _ -> true
                    )
                    |> Async.AwaitTask
                    |> Async.RunSynchronously

                output

            // Extract and display only the summary line (last non-empty line)
            let summaryLine =
                output.Split([| '\n'; '\r' |], System.StringSplitOptions.RemoveEmptyEntries)
                |> Array.tryLast
                |> Option.defaultValue "No output"

            printfn "Pyright summary: %s" summaryLine
        else
            printfn "Skipping type checking (use --type-check to enable)"
