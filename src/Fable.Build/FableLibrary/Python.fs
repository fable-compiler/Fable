namespace Build.FableLibrary

open System.IO
open Fake.IO
open Build.Utils
open SimpleExec

type BuildFableLibraryPython(?skipCore: bool) =
    inherit
        BuildFableLibrary(
            language = "python",
            libraryDir = Path.Combine("src", "fable-library-py"),
            sourceDir = Path.Combine("src", "fable-library-py", "fable_library"),
            buildDir = Path.Combine("temp", "fable-library-py"),
            outDir = Path.Combine("temp", "fable-library-py", "fable_library"),
            inputPatterns =
                [
                    Path.Combine("src", "fable-library-py", "**", "*.py")
                    // Type stubs, so edits to them invalidate the cached build
                    Path.Combine("src", "fable-library-py", "**", "*.pyi")
                    Path.Combine("src", "fable-library-py", "**", "*.fs")
                    // Rust extension sources, so edits to them trigger a maturin rebuild
                    Path.Combine("src", "fable-library-py", "**", "*.rs")
                    Path.Combine("src", "fable-library-py", "Cargo.toml")
                    Path.Combine("src", "fable-library-py", "Cargo.lock")
                    Path.Combine("src", "fable-library-py", "pyproject.toml")
                    Path.Combine("src", "fable-library-py", "uv.lock")
                    Path.Combine("src", "fable-library-ts", "**", "*.fs")
                ]
        )

    let skipCore = defaultArg skipCore false

    static member InstallInRootVenv(?forceCore: bool) =
        let crateDir = Path.Combine("temp", "fable-library-py")
        let manifest = Path.Combine(crateDir, "Cargo.toml")
        let targetDir = Path.Combine(".build-cache", "fable-library-core")

        let rustInputs =
            [
                manifest
                Path.Combine(crateDir, "Cargo.lock")
                yield! Directory.GetFiles(Path.Combine(crateDir, "src"), "*.rs", SearchOption.AllDirectories)
            ]

        // Without --group, maturin installs the `dev` group of fable-library-py
        let develop () =
            Command.Run(
                "uv",
                $"run maturin develop --release -m {manifest} --target-dir {targetDir} --group pyproject.toml:dev"
            )

        let mutable developed = false

        // Cargo compares mtimes, and the copy stage keeps the mtime of the source files
        IncrementalBuild.run
            "fable-library-core-sources"
            (defaultArg forceCore false)
            rustInputs
            [ targetDir ]
            (fun () ->
                for file in rustInputs do
                    File.SetLastWriteTimeUtc(file, System.DateTime.UtcNow)

                develop ()
                developed <- true
            )

        if not developed then
            develop ()

    override this.CopyStage() =
        // Copy all Python/F# files to the build directory
        Directory.GetFiles(this.LibraryDir, "*") |> Shell.copyFiles this.BuildDir
        // Note: top-level *.pyi are deliberately not copied. They are stubs for the
        // modules generated from F# (list, choice), and would shadow the real ones.
        Directory.GetFiles(this.SourceDir, "*.py") |> Shell.copyFiles this.OutDir

        // PEP 561 marker. It has to sit *inside* the package directory for type
        // checkers to read the stubs at all, and the `*.py` filter above drops it --
        // which is why every published wheel so far has shipped `core/*.pyi` that no
        // consumer could see.
        [ Path.Combine(this.SourceDir, "py.typed") ] |> Shell.copyFiles this.OutDir

        // Python extension modules
        Directory.GetFiles(Path.Combine(this.SourceDir, "core"), "*")
        |> Shell.copyFiles (Path.Combine(this.OutDir, "core"))

        // Rust sources for building the extension modules
        Directory.GetFiles(Path.Combine(this.LibraryDir, "src"), "*")
        |> Shell.copyFiles (Path.Combine(this.BuildDir, "src"))

    override this.PostFableBuildStage() =
        if skipCore then
            printfn "Skipping fable-library-core (Rust) build"
        else
            BuildFableLibraryPython.InstallInRootVenv()

        // Fix issues with Fable .fsproj not supporting links, so we need to copy the
        // files ourself to the output directory
        let linkedFileFolder =
            Path.Combine(this.BuildDir, "fable_library", "fable-library-ts")

        Directory.GetFiles(linkedFileFolder, "*") |> Shell.copyFiles this.OutDir

        Shell.deleteDir (this.BuildDir </> "fable_library/fable-library-ts")

        // Run Ruff linter checking import sorting, removing unused imports, and fix any issues
        Command.Run("uv", $"run ruff check --select I,F401 --fix {this.BuildDir}")
        // Run Ruff formatter on all generated files
        Command.Run("uv", $"run ruff format {this.BuildDir}")
