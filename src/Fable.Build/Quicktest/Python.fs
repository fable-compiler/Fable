module Build.Quicktest.Python

open Build.FableLibrary
open Build.Quicktest.Core

let handle (args: string list) =
    let forceFableLibrary = "--force-fable-library"
    let isForced = args |> List.contains forceFableLibrary
    let fableLibrary = BuildFableLibraryPython(skipCore = true)

    fableLibrary.Run(isForced)
    // A root uv sync removes fable-library even when the library build is up to date
    BuildFableLibraryPython.InstallInRootVenv(forceCore = isForced)

    genericQuicktest
        {
            Language = "python"
            FableLibBuilder = fableLibrary
            ProjectDir = "src/quicktest-py"
            Extension = ".py"
            RunMode = RunWatchCommand "uv run python quicktest.py"
        }
        (args |> List.filter ((<>) forceFableLibrary))
