module Fable.Tests.Compiler.WatchProject

open Fable
open Util.Testing
open Fable.Tests.Compiler.Util.Compiler

let private library =
    """
module Library

let inline twice (x: int) = x + x

let firstOrZero (x: int option) =
    match x with
    | Some x -> x
"""

let private page = "module Page\n\nlet size = 1\nlet title = \"page\"\n"

let private program = "module Program\n\nlet title = Page.title\n\n[<EntryPoint>]\nlet main _ = 0\n"

let private user = "module User\n\nlet four = Library.twice 2\n"

let private allFiles = [ "Library.fs"; "User.fs"; "Page.fs"; "Program.fs" ]

let private session = WatchSession("Project")

let private start =
    lazy
        session.Start [
            session.ProjectFile allFiles
            "Library.fs", library
            "User.fs", user
            "Page.fs", page
            "Program.fs", program
        ]

let private testInSession name test =
    testCase name <| fun () ->
      session.Record(fun () ->
        start.Force()
        test ()
      )

/// Adds a file to the project, checks the result, then removes the file
let private withNewFile (file: string * string) (projectFiles: string list) check =
    session.Edit [ file; session.ProjectFile projectFiles ]
    check ()
    session.Edit [ session.ProjectFile allFiles ]
    session.Errors |> equal []

let private rustSession = WatchSession("Rust", Rust)

let private startRust =
    lazy
        rustSession.Start [
            rustSession.ProjectFile [ "First.fs"; "Middle.fs"; "Last.fs" ]
            "First.fs", "module First\n\nlet value = 1\n"
            "Middle.fs", "module Middle\n\nlet value = 2\n"
            "Last.fs", "module Last\n\nlet value = 3\n"
        ]

let private testInRustSession name test =
    testCase name <| fun () ->
      rustSession.Record(fun () ->
        startRust.Force()
        test ()
      )

/// Saves the project, then `secondSave` some time after the message, and waits for the result of both
let private testSecondSave description message delays pageSource getFile expected =
    testInSession $"A {description} is not lost" <| fun () ->
      session.Edit [ "Page.fs", pageSource ]

      for (delay: int) in delays do
        let constant = $"AFTER_{delay}"
        session.Clear()

        session.WriteFiles [
            session.ProjectFile(allFiles, $"<DefineConstants>$(DefineConstants);{constant}</DefineConstants>")
        ]

        session.WaitForMessage message
        System.Threading.Thread.Sleep delay
        session.WriteFiles [ getFile delay ]
        session.WaitFor($"the save {delay} ms after '{message}'", fun () -> (session.Output "Page.fs").Contains(expected delay: string))

      session.Edit [ session.ProjectFile allFiles; "Page.fs", page ]

let private sourceFile (delay: int) = "Page.fs", page.Replace("size = 1", $"size = {delay + 1000}")

let private sourceOutput (delay: int) = $"size = {delay + 1000}"

let private conditionalPage =
    "module Page\n\n#if EVEN\nlet size = 2\n#endif\n#if ODD\nlet size = 1\n#endif\nlet title = \"\"\n"

let private projectFile (delay: int) =
    let constant = if delay % 20 = 0 then "EVEN" else "ODD"
    session.ProjectFile(allFiles, $"<DefineConstants>$(DefineConstants);{constant}</DefineConstants>")

// The tests share one watch session for each target, and each one leaves the files as they were
let tests =
  testList "Watch Project" [
    testInSession "A new constant compiles the whole project" <| fun () ->
      session.Edit [
        session.ProjectFile(allFiles, "<DefineConstants>$(DefineConstants);NEW_OPTION</DefineConstants>")
        "User.fs", user.Replace("twice 2", "twice 3")
      ]

      session.Errors |> equal []
      session.CompiledFiles |> equal (List.sort allFiles)
      (session.Output "User.fs").Contains "four = 6" |> equal true
      session.Edit [ session.ProjectFile allFiles; "User.fs", user ]

    testInSession "TreatWarningsAsErrors applies to the files that do not change" <| fun () ->
      session.Edit [ session.ProjectFile(allFiles, "<TreatWarningsAsErrors>true</TreatWarningsAsErrors>") ]
      session.Errors |> List.exists (fun error -> error.Contains "Library.fs(7,") |> equal true
      session.Edit [ session.ProjectFile allFiles ]
      session.Errors |> equal []
      session.HasMessage "Library.fs(7," |> equal true

    testInSession "A new output type compiles the whole project" <| fun () ->
      let name, content = session.ProjectFile allFiles
      session.Edit [ name, content.Replace(">Exe<", ">Library<") ]
      session.CompiledFiles |> equal (List.sort allFiles)
      session.Edit [ name, content ]

    testInSession "A project saved without a relevant change compiles nothing" <| fun () ->
      session.Edit [ session.ProjectFile(allFiles, "<Description>Other</Description>") ]
      session.HasMessage "Parsing " |> equal true
      session.CompiledFiles |> equal []
      session.Edit [ session.ProjectFile allFiles ]

    testInSession "The removal of a file shows the errors of its users" <| fun () ->
      session.Edit [ session.ProjectFile [ "Library.fs"; "User.fs"; "Program.fs" ] ]
      session.HasMessage "Program.fs(3,13)" |> equal true
      session.Edit [ session.ProjectFile allFiles ]
      session.Errors |> equal []

    testInSession "A file moved below its user shows an error" <| fun () ->
      session.Edit [ session.ProjectFile [ "Library.fs"; "User.fs"; "Program.fs"; "Page.fs" ] ]
      session.HasMessage "Program.fs(3,13)" |> equal true
      session.Edit [ session.ProjectFile allFiles ]
      session.Errors |> equal []

    testInSession "A new file can hide a name of the files below it" <| fun () ->
      let shadow = "Shadow.fs", "[<AutoOpen>]\nmodule Shadow\n\nmodule Page =\n    let title = \"shadow\"\n"

      withNewFile shadow [ "Library.fs"; "User.fs"; "Page.fs"; "Shadow.fs"; "Program.fs" ] (fun () ->
        (session.Output "Program.fs").Contains "./Shadow.fs.js" |> equal true
      )

    testInSession "A new signature file can remove a name from the files below it" <| fun () ->
      let signature = "Page.fsi", "module Page\n\nval size: int\n"

      withNewFile signature [ "Library.fs"; "User.fs"; "Page.fsi"; "Page.fs"; "Program.fs" ] (fun () ->
        session.HasMessage "Program.fs(3,18)" |> equal true
      )

    testInSession "A new last file shows the errors of the previous one" <| fun () ->
      withNewFile ("After.fs", "module After\n") (allFiles @ [ "After.fs" ]) (fun () ->
        session.HasMessage "code 433" |> equal true
      )

    testInSession "A new file with the module of another one shows an error" <| fun () ->
      withNewFile ("Page2.fs", page) [ "Library.fs"; "User.fs"; "Page2.fs"; "Page.fs"; "Program.fs" ] (fun () ->
        session.HasMessage "code 239" |> equal true
      )

    testInSession "A new fable-disable directive applies" <| fun () ->
      let code = "\nlet starts = \"abc\".StartsWith(\"a\", true, System.Globalization.CultureInfo.InvariantCulture)"
      session.Edit [ "User.fs", user + code ]
      session.HasMessage "FABLE0100" |> equal true
      session.Edit [ "User.fs", user + code + " // fable-disable-line FABLE0100" ]
      session.HasMessage "FABLE" |> equal false
      session.Edit [ "User.fs", user ]

    testInSession "A signature change shows the warnings of the files that depend on it" <| fun () ->
      session.Edit [ "Program.fs", program.Replace("Page.title", "Page.title.GetType()") ]
      session.HasMessage "FABLE0111" |> equal false
      session.Edit [ "Page.fs", page.Replace("title =", "title: obj =") ]
      session.HasMessage "FABLE0111" |> equal true
      session.Edit [ "Page.fs", page; "Program.fs", program ]

    testSecondSave "source file saved during the parse of the project" "Parsing" [ 0; 150; 300; 450; 600; 750; 900 ] (page + "\n") sourceFile sourceOutput

    testSecondSave "source file saved after the parse of the project" "parsed in" [ 0; 10; 20; 40; 80; 160 ] (page + "\n") sourceFile sourceOutput

    testSecondSave
      "project file saved during the parse of the project"
      "Parsing"
      [ 0; 150; 300; 450; 600; 750; 900 ]
      conditionalPage
      projectFile
      (fun delay -> if delay % 20 = 0 then "size = 2" else "size = 1")

    testSecondSave
      "project file saved after the parse of the project"
      "parsed in"
      [ 0; 10; 20; 50; 80; 150 ]
      conditionalPage
      projectFile
      (fun delay -> if delay % 20 = 0 then "size = 2" else "size = 1")

    testInSession "A project that is broken for a moment does not end the session" <| fun () ->
      let name, content = session.ProjectFile allFiles
      session.Edit [ name, content.Substring(0, content.Length / 2) ]
      session.Errors |> List.exists (fun error -> error.Contains "Project.fsproj") |> equal true

      session.Edit [ "Page.fs", page.Replace("size = 1", "size = 5") ]
      (session.Output "Page.fs").Contains "size = 5" |> equal true
      session.Errors |> List.exists (fun error -> error.Contains "Project.fsproj") |> equal true

      session.Edit [ name, content ]
      session.Errors |> equal []
      session.Edit [ "Page.fs", page ]
      session.Errors |> equal []

    testInSession "An edit that keeps the date and the size of a file is not lost" <| fun () ->
      let path = System.IO.Path.Join(session.ProjDir, "Page.fs")
      let date = System.IO.File.GetLastWriteTimeUtc path
      session.Clear()
      session.WriteFiles [ "Page.fs", page.Replace("size = 1", "size = 6") ]
      System.IO.File.SetLastWriteTimeUtc(path, date)
      session.WaitForMessage "Watching "
      (session.Output "Page.fs").Contains "size = 6" |> equal true
      session.Edit [ "Page.fs", page ]

    testInSession "A file that is new for a pattern of the project is compiled" <| fun () ->
      System.IO.Directory.CreateDirectory(System.IO.Path.Join(session.ProjDir, "pages")) |> ignore
      session.Edit [ "pages/First.fs", "module First\n"; session.ProjectFile("pages/*.fs" :: allFiles) ]
      session.Errors |> equal []

      session.Edit [ "pages/Second.fs", "module Second\n\nlet second = 2\n" ]
      session.WaitFor("the new file", fun () -> (session.Output "pages/Second.fs").Contains "second = 2")
      session.Errors |> equal []

      session.Clear()
      System.IO.File.Delete(System.IO.Path.Join(session.ProjDir, "pages/Second.fs"))
      session.WaitForMessage "Watching "
      session.Errors |> equal []
      session.CompiledFiles |> equal (List.sort ("pages/First.fs" :: allFiles))
      session.Edit [ session.ProjectFile allFiles ]

    testCase "Beam: two files with the same module name do not end the session" <| fun () ->
      let session = WatchSession("Beam", Beam)
      let allFiles = [ "Page.fs"; "Program.fs" ]

      session.Record(fun () ->
        session.Start [ session.ProjectFile allFiles; "Page.fs", page; "Program.fs", program ]
        System.IO.Directory.CreateDirectory(System.IO.Path.Join(session.ProjDir, "other")) |> ignore
        session.Edit [
            "other/Page.fs", "module Other.Page\n"
            "other_page.fs", "module OtherPage\n"
            session.ProjectFile([ "other/Page.fs"; "other_page.fs" ] @ allFiles)
        ]
        session.Errors |> List.exists (fun error -> error.Contains "Erlang module names must be unique") |> equal true
        session.Edit [ session.ProjectFile allFiles ]
        session.Errors |> equal []
      )

    testInSession "A change of Directory.Build.props compiles the whole project" <| fun () ->
      let props = "Directory.Build.props"
      let content constants = $"<Project><PropertyGroup><DefineConstants>{constants}</DefineConstants></PropertyGroup></Project>"
      session.Edit [ "Page.fs", conditionalPage ]

      // The file did not exist at the start of the session
      session.Edit [ props, content "ODD" ]
      (session.Output "Page.fs").Contains "size = 1" |> equal true
      session.CompiledFiles |> equal (List.sort allFiles)

      session.Edit [ props, content "EVEN" ]
      (session.Output "Page.fs").Contains "size = 2" |> equal true

      session.Edit [ props, "<Project />"; "Page.fs", page ]
      session.Errors |> equal []

    testInRustSession "Rust: a new file is imported in the last file" <| fun () ->
      rustSession.Edit [
        "New.fs", "module New\n\nlet value = 2\n"
        rustSession.ProjectFile [ "First.fs"; "Middle.fs"; "New.fs"; "Last.fs" ]
      ]

      (rustSession.Output "Last.fs").Contains "New.fs.rs" |> equal true

    testInRustSession "Rust: a project saved without a relevant change compiles nothing" <| fun () ->
      rustSession.Edit [
        rustSession.ProjectFile([ "First.fs"; "Middle.fs"; "New.fs"; "Last.fs" ], "<Description>Other</Description>")
      ]

      rustSession.CompiledFiles |> equal []
  ]
