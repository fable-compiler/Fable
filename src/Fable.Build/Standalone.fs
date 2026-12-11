module Build.Standalone

open SimpleExec
open Build.Utils
open BlackFox.CommandLine
open System.IO
open Build.FableLibrary
open Fake.IO

let private projectDir = Path.Resolve("src", "fable-standalone")

let private buildDir = Path.Combine(projectDir, "temp")

let private distDir = Path.Combine(projectDir, "dist")

let compile () =

    let fableArgs =
        CmdLine.concat
            [
                CmdLine.empty
                |> CmdLine.appendRaw "src"
                |> CmdLine.appendPrefix "--outDir" buildDir
                |> CmdLine.appendPrefix "--lang" "javascript"

            // if isWatch then
            //     CmdLine.empty
            //     |> CmdLine.appendRaw "--watch"
            //     |> CmdLine.appendPrefix "--run" "rollup"
            //     // |> CmdLine.appendRaw rollupArgs
            //     |> CmdLine.appendRaw "--watch"
            ]

    // Clean destination folders and ensure they exist
    Directory.clean buildDir

    // Build standalone bundle
    Command.Fable(fableArgs, workingDirectory = projectDir)

let bundle (minify: bool) =
    Directory.clean distDir

    let entry = buildDir </> "bundle-entry.js"

    // The worker reads this global after importScripts, fable-compiler-js after import
    File.WriteAllText(
        entry,
        """import * as standalone from "./Main.js";
globalThis.__FABLE_STANDALONE__ = { ...standalone };
"""
    )

    Command.Run(
        "npx",
        CmdLine.empty
        |> CmdLine.appendRaw "esbuild"
        |> CmdLine.appendRaw entry
        |> CmdLine.appendRaw "--bundle"
        |> CmdLine.appendRaw $"""--outfile={(buildDir </> "bundle.js")}"""
        |> CmdLine.appendRaw "--format=iife"
        |> CmdLine.toString,
        workingDirectory = projectDir
    )

    // While it bundles, esbuild does not minify `c ? f(x) : f(x)` to `f(x)` when `f` is imported
    Command.Run(
        "npx",
        CmdLine.empty
        |> CmdLine.appendRaw "esbuild"
        |> CmdLine.appendRaw (buildDir </> "bundle.js")
        |> CmdLine.appendRaw $"""--outfile={(distDir </> "bundle.min.js")}"""
        |> CmdLine.appendRaw "--format=esm"
        |> CmdLine.appendIf minify "--minify"
        |> CmdLine.toString,
        workingDirectory = projectDir
    )

let build (minify: bool) =
    compile ()
    bundle minify

let handle (args: string list) =
    let minify = args |> List.contains "--no-minify" |> not

    Command.Run("npm", "install", workingDirectory = projectDir)

    BuildFableLibraryJavaScript().Run()

    build minify
    WorkerJs.handle args
