namespace Fable.Compiler

open System
open System.IO
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.SourceCodeServices
open FSharp.Compiler.Diagnostics
open Fable
open Fable.Transforms.State
open Fable.Transforms
open Fable.Compiler.ProjectCracker
open Fable.Compiler.Util

type TypeCheckProjectResult =
    {
        Assemblies: FSharp.Compiler.Symbols.FSharpAssembly list
        ProjectCheckResults: FSharpCheckProjectResults
    }

type FableASTResult =
    {
        /// The current file transformed into the Fable AST
        FableAST: AST.Fable.File
        /// Everything the compiler reported: the diagnostics of the F# project as checked up to
        /// the current file, tagged "FSHARP", followed by the logs Fable raised while
        /// transforming that file, tagged "FABLE".
        Logs: LogEntry array
    }

type CompileResult =
    {
        /// A map of absolute file path to transpiled JavaScript code
        CompiledFiles: Map<string, string>
        /// Everything the compiler reported: the diagnostics of the entire checked F# project,
        /// tagged "FSHARP", followed by the logs Fable raised while translating the compiled
        /// files, tagged "FABLE".
        Logs: LogEntry array
    }

type BabelWriter
    (
        com: Compiler,
        pathResolver: PathResolver,
        projectFile: string,
        sourcePath: string,
        targetPath: string,
        ?fileExt: string
    )
    =
    let fileExt = Option.defaultValue ".js" fileExt
    let sourceDir = Path.GetDirectoryName(sourcePath)
    let targetDir = Path.GetDirectoryName(targetPath)
    let memoryStream = new MemoryStream()
    let streamWriter = new StreamWriter(memoryStream)
    do streamWriter.NewLine <- "\n"

    // let mapGenerator = lazy (SourceMapSharp.SourceMapGenerator(?sourceRoot = cliArgs.SourceMapsRoot))

    member x.ReadContentAsString() : Async<string> =
        async {
            do! streamWriter.FlushAsync() |> Async.AwaitTask
            memoryStream.Position <- 0L
            let streamReader = new StreamReader(memoryStream)
            return! (streamReader.ReadToEndAsync() |> Async.AwaitTask)
        }

    interface Printer.Writer with
        // Don't dispose the stream here because we need to access the memory stream to check if file has changed
        member _.Dispose() = ()

        member _.Write(str) =
            streamWriter.WriteAsync(str) |> Async.AwaitTask

        member _.MakeImportPath(path) =
            let projDir = Path.GetDirectoryName(projectFile)

            let path =
                // TODO: Check precompiled out path for other languages too
                match pathResolver.TryPrecompiledOutPath(sourceDir, path) with
                | Some path -> Imports.getRelativePath sourceDir path
                | None -> path

            // TODO: used to be cliArgs.outDir, could be wrong.
            let path =
                Imports.getImportPath pathResolver sourcePath targetPath projDir (Some targetDir) path

            // Here, we deviate from what the regular compiler does as we are never writing to disk.
            // We don't have the original file name collision problem.
            if path.EndsWith(".fs", StringComparison.Ordinal) then
                Fable.Path.ChangeExtension(path, fileExt)
            else
                path

        member _.AddLog(msg, severity, ?range) =
            com.AddLog(msg, severity, ?range = range, fileName = com.CurrentFile)

        member _.AddSourceMapping(srcLine, srcCol, genLine, genCol, file, displayName) =
            //
            ()
//     if cliArgs.SourceMaps then
//         let generated: SourceMapSharp.Util.MappingIndex = { line = genLine; column = genCol }
//         let original: SourceMapSharp.Util.MappingIndex = { line = srcLine; column = srcCol }
//         let targetPath = Path.normalizeFullPath targetPath
//         let sourcePath = defaultArg file sourcePath |> Path.getRelativeFileOrDirPath false targetPath false
//         mapGenerator.Force().AddMapping(generated, original, source=sourcePath, ?name=displayName)

module CodeServices =

    // FCS keeps the first spelling registered for a file and drops diagnostics whose file name differs from it
    let checkerFileName (fileName: string) =
        (FSharp.Compiler.Text.Range.mkFirstLineOfFile fileName).FileName

    let checkerFileNames (fileNames: string[]) (sourceReader: SourceReader) =
        let checkerNames = Array.map checkerFileName fileNames
        let originalNames = Array.zip checkerNames fileNames |> Map.ofArray

        let checkerSourceReader fileName =
            match Map.tryFind fileName originalNames with
            | Some originalName -> sourceReader originalName
            | None -> sourceReader fileName

        checkerNames, checkerSourceReader

    let getFSharpDiagnostics (diagnostics: FSharpDiagnostic array) =
        diagnostics
        |> Array.map (fun er ->
            let severity =
                match er.Severity with
                | FSharpDiagnosticSeverity.Hidden
                | FSharpDiagnosticSeverity.Info -> Severity.Info
                | FSharpDiagnosticSeverity.Warning -> Severity.Warning
                | FSharpDiagnosticSeverity.Error -> Severity.Error

            let range =
                AST.SourceLocation.Create(
                    start =
                        {
                            line = er.StartLine
                            column = er.StartColumn + 1
                        },
                    ``end`` =
                        {
                            line = er.EndLine
                            column = er.EndColumn + 1
                        }
                )

            let msg = $"%s{er.Message} (code %i{er.ErrorNumber})"

            LogEntry.Make(severity, msg, fileName = Path.normalizePath er.FileName, range = range, tag = "FSHARP")
        )

    let compileFileToJs
        (com: Compiler)
        (pathResolver: PathResolver)
        (outPath: string)
        (fileExt: string)
        : Async<string>
        =
        async {
            let babel =
                FSharp2Fable.Compiler.transformFile com
                |> FableTransforms.transformFile com
                |> Fable2Babel.Compiler.transformFile com

            use writer =
                new BabelWriter(com, pathResolver, com.ProjectFile, com.CurrentFile, outPath, fileExt = fileExt)

            do! BabelPrinter.run writer babel
            let! output = writer.ReadContentAsString()
            return output
        }

    let typeCheckProject
        (sourceReader: SourceReader)
        (checker: InteractiveChecker)
        (cliArgs: CliArgs)
        (crackerResponse: CrackerResponse)
        : Async<TypeCheckProjectResult>
        =
        async {
            let! assemblies = checker.GetImportedAssemblies()

            let fileNames, checkerSourceReader =
                checkerFileNames crackerResponse.ProjectOptions.SourceFiles sourceReader

            let! checkProjectResult =
                checker.ParseAndCheckProject(cliArgs.ProjectFile, fileNames, checkerSourceReader)

            return
                {
                    Assemblies = assemblies
                    ProjectCheckResults = checkProjectResult
                }
        }

    let compileFileToFableAST
        (sourceReader: SourceReader)
        (checker: InteractiveChecker)
        (cliArgs: CliArgs)
        (crackerResponse: CrackerResponse)
        (currentFile: string)
        : Async<FableASTResult>
        =
        async {
            let! assemblies = checker.GetImportedAssemblies()

            let fileNames, checkerSourceReader =
                checkerFileNames crackerResponse.ProjectOptions.SourceFiles sourceReader

            // Type-check the project up until the current file.
            let! checkProjectResult =
                checker.ParseAndCheckProject(
                    cliArgs.ProjectFile,
                    fileNames,
                    checkerSourceReader,
                    lastFile = checkerFileName currentFile
                )

            let fableProj =
                Project.From(
                    cliArgs.ProjectFile,
                    crackerResponse.ProjectOptions,
                    checkProjectResult.AssemblyContents.ImplementationFiles,
                    assemblies,
                    Log.log,
                    getPlugin = Reflection.loadType cliArgs
                )

            let opts = cliArgs.CompilerOptions

            let fableLibDir = Path.getRelativePath currentFile crackerResponse.FableLibDir

            let compiler: CompilerImpl =
                CompilerImpl(
                    currentFile,
                    fableProj,
                    opts,
                    fableLibDir,
                    crackerResponse.OutputType,
                    ?outDir = cliArgs.OutDir,
                    warningSuppression =
                        WarningSuppression.Resolver.FromCompilerOptions(
                            crackerResponse.ProjectOptions.OtherOptions,
                            sourceReader
                        )
                )

            // TODO: make it configurable if FableTransforms.transformFile is applied?
            let fableAST =
                FSharp2Fable.Compiler.transformFile (compiler :> Compiler)
                |> FableTransforms.transformFile (compiler :> Compiler)

            return
                {
                    FableAST = fableAST
                    Logs = Array.append (getFSharpDiagnostics checkProjectResult.Diagnostics) compiler.Logs
                }
        }

    let compileMultipleFilesToJavaScript
        (sourceReader: SourceReader)
        (pathResolver: PathResolver)
        (cliArgs: CliArgs)
        (crackerResponse: CrackerResponse)
        (typeCheckProjectResult: TypeCheckProjectResult)
        (inputFiles: string seq)
        : Async<CompileResult>
        =
        async {
            let fableProj =
                Project.From(
                    cliArgs.ProjectFile,
                    crackerResponse.ProjectOptions,
                    typeCheckProjectResult.ProjectCheckResults.AssemblyContents.ImplementationFiles,
                    typeCheckProjectResult.Assemblies,
                    Log.log,
                    getPlugin = Reflection.loadType cliArgs
                // ?precompiledInfo =
                //     (projCracked.PrecompiledInfo |> Option.map (fun i -> i :> _)),
                )

            let opts = cliArgs.CompilerOptions

            let warningSuppression =
                WarningSuppression.Resolver.FromCompilerOptions(
                    crackerResponse.ProjectOptions.OtherOptions,
                    sourceReader
                )

            let! results =
                inputFiles
                |> Seq.map (fun currentFile ->
                    async {
                        let fableLibDir = Path.getRelativePath currentFile crackerResponse.FableLibDir

                        let compiler: CompilerImpl =
                            CompilerImpl(
                                currentFile,
                                fableProj,
                                opts,
                                fableLibDir,
                                crackerResponse.OutputType,
                                ?outDir = cliArgs.OutDir,
                                warningSuppression = warningSuppression
                            )

                        let outputPath =
                            Path.ChangeExtension(currentFile, cliArgs.CompilerOptions.FileExtension)

                        let! js =
                            compileFileToJs
                                (compiler :> Compiler)
                                pathResolver
                                outputPath
                                cliArgs.CompilerOptions.FileExtension

                        // `AddLog` is not thread-safe, so every file keeps its own compiler and
                        // the logs are gathered once all files are done.
                        return (currentFile, js), compiler.Logs
                    }
                )
                |> Async.Parallel

            let compiledFiles, fableLogs = Array.unzip results

            return
                {
                    CompiledFiles = Map.ofArray compiledFiles
                    Logs =
                        Array.append
                            (getFSharpDiagnostics typeCheckProjectResult.ProjectCheckResults.Diagnostics)
                            (Array.concat fableLogs)
                }
        }

    let compileFileToJavaScript
        (sourceReader: SourceReader)
        (checker: InteractiveChecker)
        (pathResolver: PathResolver)
        (cliArgs: CliArgs)
        (crackerResponse: CrackerResponse)
        (currentFile: string)
        : Async<CompileResult>
        =
        async {
            let signatureFile =
                crackerResponse.ProjectOptions.SourceFiles
                |> Array.tryFind (fun f -> f = String.Concat(currentFile, "i"))

            let fileNames, checkerSourceReader =
                checkerFileNames crackerResponse.ProjectOptions.SourceFiles sourceReader

            let originalFileNames =
                Array.zip fileNames crackerResponse.ProjectOptions.SourceFiles |> Map.ofArray

            let! dependentFiles =
                checker.GetDependentFiles(
                    checkerFileName (Option.defaultValue currentFile signatureFile),
                    fileNames,
                    checkerSourceReader
                )

            let dependentFiles =
                dependentFiles
                |> Array.map (fun f -> Map.tryFind f originalFileNames |> Option.defaultValue f)

            Log.info (
                sprintf
                    "Dependent files for %s are:\n%s"
                    (Option.defaultValue currentFile signatureFile)
                    (String.concat "\n" dependentFiles)
            )

            let lastFile =
                if Array.isEmpty dependentFiles then
                    currentFile
                else
                    Array.last dependentFiles

            let! assemblies = checker.GetImportedAssemblies()

            // Type-check the project up until the last dependent file.
            let! checkProjectResult =
                checker.ParseAndCheckProject(
                    cliArgs.ProjectFile,
                    fileNames,
                    checkerSourceReader,
                    lastFile = checkerFileName lastFile
                )

            let fableProj =
                Project.From(
                    cliArgs.ProjectFile,
                    crackerResponse.ProjectOptions,
                    checkProjectResult.AssemblyContents.ImplementationFiles,
                    assemblies,
                    Log.log,
                    getPlugin = Reflection.loadType cliArgs
                )

            let opts = cliArgs.CompilerOptions

            let warningSuppression =
                WarningSuppression.Resolver.FromCompilerOptions(
                    crackerResponse.ProjectOptions.OtherOptions,
                    sourceReader
                )

            let! results =
                dependentFiles
                |> Array.filter (fun filePath -> not (filePath.EndsWith(".fsi", StringComparison.Ordinal)))
                |> Array.map (fun currentFile ->
                    async {
                        let fableLibDir = Path.getRelativePath currentFile crackerResponse.FableLibDir

                        let compiler: CompilerImpl =
                            CompilerImpl(
                                currentFile,
                                fableProj,
                                opts,
                                fableLibDir,
                                crackerResponse.OutputType,
                                ?outDir = cliArgs.OutDir,
                                warningSuppression = warningSuppression
                            )

                        let outputPath = Path.ChangeExtension(currentFile, ".js")

                        let! js =
                            compileFileToJs
                                (compiler :> Compiler)
                                pathResolver
                                outputPath
                                cliArgs.CompilerOptions.FileExtension

                        // `AddLog` is not thread-safe, so every file keeps its own compiler and
                        // the logs are gathered once all files are done.
                        return (currentFile, js), compiler.Logs
                    }
                )
                |> Async.Parallel

            let compiledFiles, fableLogs = Array.unzip results

            return
                {
                    CompiledFiles = Map.ofArray compiledFiles
                    Logs = Array.append (getFSharpDiagnostics checkProjectResult.Diagnostics) (Array.concat fableLogs)
                }
        }
