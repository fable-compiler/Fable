/// This module gets the F# compiler arguments from .fsproj as well as some
/// Fable-specific tasks like tracking the sources of Fable Nuget packages
module Fable.Compiler.ProjectCracker

open FSharp.Compiler.CodeAnalysis
open Fable
open Fable.AST
open Fable.Compiler.Util

type CachedPackage =
    {
        PackageId: string
        Version: string
        SourcePaths: string array
    }

type CacheInfo =
    {
        Version: string
        FableOptions: CompilerOptions
        ProjectPath: string
        SourcePaths: string array
        FSharpOptions: string array
        References: string list
        OutDir: string option
        FableLib: string option
        FableLibDir: string
        FableModulesDir: string
        OutputType: OutputType
        TargetFramework: string option
        Configuration: string
        Exclude: string list
        Replace: Map<string, string>
        SourceMaps: bool
        SourceMapsRoot: string option
        TreatWarningsAsErrors: bool
        Packages: CachedPackage array
        Precompile: bool
    }

type CrackerOptions =
    new: cliArgs: CliArgs * evaluateOnly: bool -> CrackerOptions
    member NoCache: bool
    member CacheInfo: CacheInfo option
    member FableModulesDir: string
    member FableOptions: CompilerOptions
    member FableLib: string option
    member RootDir: string
    member OutDir: string option
    member Configuration: string
    member Exclude: string list
    member Replace: Map<string, string>
    member Precompile: bool
    member PrecompiledLib: string option
    member NoRestore: bool
    member ProjFile: string
    member SourceMaps: bool
    member SourceMapsRoot: string option
    member EvaluateOnly: bool
    member BuildDll: normalizedDllPath: string -> unit
    member WaitForBuiltDlls: unit -> unit

type CrackerResponse =
    {
        FableLibDir: string
        FableModulesDir: string
        References: string list
        ProjectOptions: FSharpProjectOptions
        OutputType: OutputType
        TargetFramework: string option
        PrecompiledInfo: PrecompiledInfoImpl option
        CanReuseCompiledFiles: bool
        TreatWarningsAsErrors: bool
        Packages: PrecompiledPackageJson array
        DllReferences: string array
    }

type ProjectOptionsResponse =
    {
        ProjectOptions: string array
        ProjectReferences: string array
        OutputType: string option
        TargetFramework: string option
    }

[<Interface>]
type ProjectCrackerResolver =
    abstract member GetProjectOptionsFromProjectFile:
        isMain: bool * options: CrackerOptions * projectFile: string -> ProjectOptionsResponse

/// The files that a project imports: `Directory.Build.props` and similar files, and the `Import` elements
/// with a path that does not need an evaluation of the project
val getProjectImports: projFile: string -> string list

val getFullProjectOpts: resolver: ProjectCrackerResolver -> opts: CrackerOptions -> CrackerResponse
