module Build.Test.Beam

open Build.FableLibrary
open System.IO
open Build.Utils
open BlackFox.CommandLine
open SimpleExec

let private buildDir = Path.Resolve("temp", "tests", "Beam")
let private sourceDir = Path.Resolve("tests", "Beam")
let private testRunnerSrc = Path.Resolve("tests", "Beam", "erl_test_runner.erl")

// OTP app name derived from Fable.Tests.Beam.fsproj — computed the same way
// generateBeamScaffold does: replace dots/hyphens with underscores, lowercase.
let private testProjectName =
    Path.GetFileNameWithoutExtension("Fable.Tests.Beam.fsproj").Replace('.', '_').Replace('-', '_').ToLowerInvariant()

/// Collect the ebin directories rebar3 produced, for `-pa`.
let private ebinArgs (projectBuildDir: string) =
    let libDir = Path.Combine(projectBuildDir, "_build", "default", "lib")

    if Directory.Exists(libDir) then
        Directory.GetDirectories(libDir)
        |> Array.map (fun d -> Path.Combine(d, "ebin"))
        |> Array.filter Directory.Exists
        |> Array.map (fun d -> $"-pa \"{d}\"")
        |> String.concat " "
    else
        ""

/// Run an Erlang expression, returning its stdout and exit code.
///
/// Driven through `Process` rather than `Command.Run`/`Command.ReadAsync` for two reasons: those
/// throw on a non-zero exit, and a non-zero exit is exactly what one of these programs is supposed
/// to produce; and the assertions below compare non-ASCII text, which needs the child's stdout
/// decoded as UTF-8. `Command.ReadAsync` decodes with the ambient console encoding, which is UTF-8
/// on the Linux CI runner but the console codepage on Windows — mangling `✓` for a developer
/// running the suite locally, in a failure that says nothing about what actually went wrong.
let private runErl (workingDir: string) (paArgs: string) (expr: string) =
    let startInfo =
        System.Diagnostics.ProcessStartInfo(
            FileName = "erl",
            Arguments = $"-noshell {paArgs} -eval \"{expr}\" -s init stop",
            WorkingDirectory = workingDir,
            UseShellExecute = false,
            RedirectStandardOutput = true,
            RedirectStandardError = true,
            StandardOutputEncoding = System.Text.Encoding.UTF8,
            StandardErrorEncoding = System.Text.Encoding.UTF8
        )

    use proc = System.Diagnostics.Process.Start(startInfo)

    // Read both streams before waiting: a child that fills one pipe's buffer blocks forever if
    // we are waiting on exit instead of draining.
    let stdout = proc.StandardOutput.ReadToEndAsync()
    let stderr = proc.StandardError.ReadToEndAsync()
    proc.WaitForExit()

    // stderr is folded into the returned text so a crash report reaches the failure message.
    stdout.Result + stderr.Result, proc.ExitCode

/// Compile a fixture with the local Fable CLI while retaining diagnostics and the non-zero exit code.
let private runFable (workingDir: string) (args: string list) =
    let startInfo =
        System.Diagnostics.ProcessStartInfo(
            FileName = "dotnet",
            WorkingDirectory = workingDir,
            UseShellExecute = false,
            RedirectStandardOutput = true,
            RedirectStandardError = true,
            StandardOutputEncoding = System.Text.Encoding.UTF8,
            StandardErrorEncoding = System.Text.Encoding.UTF8
        )

    for arg in FableCli.DotnetArgs @ args do
        startInfo.ArgumentList.Add(arg)

    use proc = System.Diagnostics.Process.Start(startInfo)
    let stdout = proc.StandardOutput.ReadToEndAsync()
    let stderr = proc.StandardError.ReadToEndAsync()
    proc.WaitForExit()
    stdout.Result + stderr.Result, proc.ExitCode

let private expect (what: string) (expected: 'a) (actual: 'a) =
    if expected <> actual then
        failwith $"BEAM test: %s{what}\n  expected: %A{expected}\n  actual:   %A{actual}"

/// Assert that a program's output contains `substring`, showing the output when it does not.
/// `expect` on a bare `output.Contains ...` reports only `expected: true / actual: false`, which
/// leaves a mismatch undiagnosable without re-running the program by hand.
let private expectContains (what: string) (substring: string) (output: string) =
    if not (output.Contains substring) then
        failwith $"BEAM test: %s{what}\n  expected output to contain: %s{substring}\n  actual output:\n%s{output}"

let private testUnsupportedDiagnostics () =
    let programSourceDir = Path.Resolve("tests", "Beam", "UnsupportedNumericLiteral")
    let programBuildDir = Path.Resolve("temp", "tests", "BeamUnsupportedNumericLiteral")
    Directory.clean programBuildDir

    let output, exitCode =
        runFable
            programBuildDir
            [
                programSourceDir
                "--outDir"
                programBuildDir
                "--lang"
                "beam"
                "--exclude"
                "Fable.Core"
                "--noCache"
            ]

    expect "unsupported numeric literal compilation fails" 1 exitCode

    expectContains
        "unsupported numeric literal has an actionable source range"
        "Program.fs(3,12): (3,31) error FABLE: Numeric literal kind 'Float16' is not supported for Beam target"
        output

    expectContains
        "colliding record fields have an actionable diagnostic"
        "Record 'Fable.Tests.UnsupportedNumericLiteral.CollidingRecord' has fields 'foo-bar' and 'foo_bar' that both compile to Erlang atom 'foo_bar_'. Rename one of the fields."
        output

    expectContains
        "colliding anonymous record fields have an actionable diagnostic"
        "Anonymous record has fields 'foo-bar' and 'foo_bar' that both compile to Erlang atom 'foo_bar_'. Rename one of the fields."
        output

    let generatedFile =
        Path.Combine(programBuildDir, "src", "unsupported_numeric_literal_program.erl")

    let generatedCode = File.ReadAllText(generatedFile)

    expect
        "unsupported numeric literal does not emit a runtime error placeholder"
        false
        (generatedCode.Contains("erlang:error(unsupported_"))

let private testIdentifierCollisionDiagnostics () =
    let programSourceDir = Path.Resolve("tests", "Beam", "CollidingMemberNames")
    let programBuildDir = Path.Resolve("temp", "tests", "BeamCollidingMemberNames")
    Directory.clean programBuildDir

    let output, exitCode =
        runFable
            programBuildDir
            [
                programSourceDir
                "--outDir"
                programBuildDir
                "--lang"
                "beam"
                "--exclude"
                "Fable.Core"
                "--noCache"
            ]

    expect "colliding member name compilation fails" 1 exitCode

    expectContains
        "colliding member names have an actionable diagnostic"
        "Declarations 'fooBar' and 'foo_bar' in 'colliding_member_names_program' compile to duplicate Erlang function 'foo_bar/0'. Rename one declaration."
        output

    expectContains
        "class-generated and module member collisions have an actionable diagnostic"
        "Declarations in 'colliding_member_names_program' compile to duplicate Erlang function 'foo_ctor/0'. Rename one declaration or change its arity."
        output

    expectContains
        "members differing only in case have an actionable diagnostic"
        "compile to duplicate Erlang function 'renderer_work/1'. Rename one declaration or change its arity."
        output

    for owner in [ "CtorFields"; "ValFields" ] do
        expectContains
            $"colliding fields on '%s{owner}' have an actionable diagnostic"
            $"Type 'Fable.Tests.CollidingMemberNames.%s{owner}' has fields 'fooBar' and 'FooBar' that both compile to Erlang atom 'field_foo_bar'. Rename one of the fields."
            output

    expectContains
        "colliding union case tags have an actionable diagnostic"
        "Union 'Fable.Tests.CollidingMemberNames.CollidingUnion' has cases 'FooBar' and 'Foo_Bar' that both compile to Erlang atom 'foo_bar'. Rename one of the cases."
        output

    expectContains
        "a CompiledName colliding with a case name has an actionable diagnostic"
        "Union 'Fable.Tests.CollidingMemberNames.CompiledNameUnion' has cases 'Tagged' and 'Foo_Bar' that both compile to Erlang atom 'foo_bar'. Rename one of the cases."
        output

    expectContains
        "colliding interface members have an actionable diagnostic"
        "Interface 'Fable.Tests.CollidingMemberNames.ICollidingMembers' has members 'FooBar' and 'Foo_Bar' that both dispatch through Erlang atom 'foo_bar'. Rename one of the members."
        output

    expectContains
        "bounded interface setter keys participate in collision diagnostics"
        "Interface 'Fable.Tests.CollidingMemberNames.ILongSetterCollision' has members"
        output

/// Compile a whole program and run it on the BEAM through the generated `main.erl` shim.
///
/// The test suite calls test functions directly and so never executes the shim — which is how the
/// shim stayed broken while the suite was green. This checks the three things a program depends on:
/// that it runs at all, that argv reaches F#, and that the entry point's return value becomes the
/// process exit code.
let private testEntryPointPrograms () =
    let compile (name: string) =
        let programSourceDir = Path.Resolve("tests", "Beam", name)
        let programBuildDir = Path.Resolve("temp", "tests", "Beam" + name)
        Directory.clean programBuildDir

        Command.Fable(
            CmdLine.empty
            |> CmdLine.appendRaw programSourceDir
            |> CmdLine.appendPrefix "--outDir" programBuildDir
            |> CmdLine.appendPrefix "--lang" "beam"
            |> CmdLine.appendPrefix "--exclude" "Fable.Core"
            |> CmdLine.appendRaw "--noCache",
            workingDirectory = programBuildDir
        )

        Command.Run("rebar3", "compile", workingDirectory = programBuildDir)
        programBuildDir, ebinArgs programBuildDir

    printfn "Running entry point program tests..."

    let buildDir, paArgs = compile "Program"

    // An [<EntryPoint>] lowers to main/1: the program must run, and see its argv.
    let output, exitCode =
        runErl buildDir paArgs "main:main([\\\"alpha\\\", \\\"beta\\\"])"

    expectContains "argv length" "argc=2" output
    expectContains "argv contents" "argv=alpha,beta" output
    expect "exit code of a successful run" 0 exitCode

    // Both console paths must agree on encoding, under the plain `erl -noshell` above with no
    // extra flags: `Console.WriteLine` wrote raw UTF-8 bytes while `printfn` wrote unicode, so
    // whichever device encoding you picked, one of them mangled non-ASCII text.
    expectContains "Console.WriteLine encodes non-ASCII" "writeline=✓ ✗ · é" output
    expectContains "printfn encodes non-ASCII" "printfn=✓ ✗ · é" output
    expectContains "Console.WriteLine of a char" "char=✓" output
    expectContains "print without a line break" "print=1" output

    // ...and its return value must become the exit code, or a failing suite looks like a passing one.
    let _, failExitCode = runErl buildDir paArgs "main:main([\\\"fail\\\"])"
    expect "exit code of a failing run" 3 failExitCode

    // main/0 forwards to main/1 with an empty argv.
    let output0, exitCode0 = runErl buildDir paArgs "main:main()"
    expectContains "argv of main/0" "argc=0" output0
    expect "exit code of main/0" 0 exitCode0

    // A program with no [<EntryPoint>] has only top-level effects, and the shim falls back to main/0.
    let noEntryBuildDir, noEntryPaArgs = compile "ProgramNoEntry"

    let noEntryOutput, noEntryExitCode =
        runErl noEntryBuildDir noEntryPaArgs "main:main()"

    expectContains "top-level effects ran" "no-entry-point program ran" noEntryOutput

    // Separate top-level effects are merged into one main/0 clause, so their temporaries shared a
    // scope and collided — the second binding was a match against the first and died with
    // `badmatch` as soon as the two values differed. Both of these must run, with their own values.
    expectContains "later top-level effects ran" "effect2=true" noEntryOutput
    expectContains "top-level effects do not share variables" "effect3=false" noEntryOutput

    // The same, through a conditional: a lone `case` binds into the enclosing clause too, so these
    // need isolating despite compiling to a single statement.
    expectContains "conditional top-level effects ran" "effect4=true" noEntryOutput
    expectContains "conditional effects do not share variables" "effect5=false" noEntryOutput

    expect "exit code without an entry point" 0 noEntryExitCode

    printfn "Entry point program tests passed"

let handle (args: string list) =
    let isWatch = args |> List.contains "--watch"
    let skipDotnetTests = args |> List.contains "--skip-dotnet-tests"
    let noDotnet = skipDotnetTests || args |> List.contains "--no-dotnet"
    let forceFableLibrary = args |> List.contains "--force-fable-library"

    BuildFableLibraryBeam().Run(forceFableLibrary)

    Directory.clean buildDir

    let fableArgs =
        CmdLine.concat
            [
                CmdLine.empty
                |> CmdLine.appendRaw sourceDir
                |> CmdLine.appendPrefix "--outDir" buildDir
                |> CmdLine.appendPrefix "--lang" "beam"
                |> CmdLine.appendPrefix "--exclude" "Fable.Core"
                |> CmdLine.appendRaw "--noCache"

                if isWatch then
                    CmdLine.empty |> CmdLine.appendRaw "--watch"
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
        if skipDotnetTests then
            printfn "Skipping .NET test execution (--skip-dotnet-tests specified)"
        else
            Command.Run("dotnet", "test -c Release", workingDirectory = sourceDir)

        // Compile tests to Erlang.
        // Fable automatically generates the rebar3 scaffold (rebar.config, .app.src,
        // per-dep rebar.config and ebin/*.app) alongside the .erl files in src/.
        Command.Fable(fableArgs, workingDirectory = buildDir)

        // Copy test runner and native Erlang helpers into src/ so rebar3 compiles them
        // as part of the project.
        let buildSrcDir = Path.Combine(buildDir, "src")

        File.Copy(testRunnerSrc, Path.Combine(buildSrcDir, "erl_test_runner.erl"), overwrite = true)

        let nativeErlDir = Path.Resolve("tests", "Beam", "erl")

        if Directory.Exists(nativeErlDir) then
            for erlFile in Directory.GetFiles(nativeErlDir, "*.erl") do
                File.Copy(erlFile, Path.Combine(buildSrcDir, Path.GetFileName(erlFile)), overwrite = true)

        // Compile everything with rebar3 using the generated scaffold.
        Command.Run("rebar3", "compile", workingDirectory = buildDir)

        // Collect all ebin directories produced by rebar3 for the -pa flags.
        let buildDefaultLib = Path.Combine(buildDir, "_build", "default", "lib")

        let ebinDirs =
            if Directory.Exists(buildDefaultLib) then
                Directory.GetDirectories(buildDefaultLib)
                |> Array.map (fun d -> Path.Combine(d, "ebin"))
                |> Array.filter Directory.Exists
            else
                [||]

        let paArgs = ebinDirs |> Array.map (fun d -> $"-pa \"{d}\"") |> String.concat " "

        // The test runner scans this directory for *_tests.beam modules.
        let projectEbinDir = Path.Combine(buildDefaultLib, testProjectName, "ebin")

        // Run Erlang test runner
        Command.Run(
            "erl",
            $"-noshell {paArgs} -eval \"erl_test_runner:main([\\\"{projectEbinDir}\\\"])\" -s init stop",
            workingDirectory = buildDir
        )

        // The suite above calls test functions directly and never runs a program end to end, so the
        // generated entry point shim is only exercised here.
        testEntryPointPrograms ()

        // Unsupported constructs must stop compilation at their source location rather than leave
        // an erlang:error placeholder that fails only when the generated code runs.
        testUnsupportedDiagnostics ()
        testIdentifierCollisionDiagnostics ()
