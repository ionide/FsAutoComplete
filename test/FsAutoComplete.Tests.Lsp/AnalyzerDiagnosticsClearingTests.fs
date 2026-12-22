module FsAutoComplete.Tests.AnalyzerDiagnosticsClearingTests

open Expecto
open FsAutoComplete.LspHelpers
open Helpers
open Utils.Server
open Utils.ServerTests
open Ionide.LanguageServerProtocol.Types
open Helpers.Expecto.ShadowedTimeouts

let private isUnusedOpen (diag: Diagnostic) = diag.Source = Some "FSAC" && diag.Code = Some(U2.C2 "FSAC0001")

let private config =
  { defaultConfigDto with
      UnusedOpensAnalyzer = Some true
  }

let private sourceWithUnusedOpen = "open System.Text\nlet alpha = 1\n"

/// Opens an untitled script that has an unused open, and checks that it is reported.
let private openWithUnusedOpen server =
  async {
    let! (doc, diags) = server |> Server.createUntitledDocument sourceWithUnusedOpen
    Expect.exists diags isUnusedOpen "The unused open should be reported first"
    return doc
  }

let private changeConfig (config: FSharpConfigDto) (doc: Document) =
  let request: FSharpConfigRequest = { FSharp = Some config }

  doc.Server.Server.WorkspaceDidChangeConfiguration
    {
      Settings = Ionide.LanguageServerProtocol.Server.serialize request
    }

let private sameProjectRoot =
  System.IO.Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "DependentFileChecking", "SameProject")

/// A.fs of the project with `body` in its module.
let private saved (body: string) =
  $"namespace SameProject\n\nmodule A =\n{body}    let hello name = printfn \"Hello %%s\" name\n"

let tests state =
  testList
    "analyzer diagnostics are cleared"
    [
      // A save checks the file twice at one version: as the open file, and with the files that depend on it. Which
      // of the two batches says that the version is analyzed is tested with AnalysisBatches.Run, where the order can
      // be set; this only checks that a save is answered, with the results of the saved text.
      serverTestListForPreparedProjects "saved file" state config (Some sameProjectRoot) (fun server ->
        [
          testCaseAsync "a save is answered with the diagnostics of the saved text"
          <| async {
            let! (doc, _) = server |> Server.openDocument "A.fs"
            use doc = doc
            let! diags = doc |> Document.saveText (saved "    open System.Text\n")
            Expect.exists diags isUnusedOpen "The new unused open should be reported"
            let! diags = doc |> Document.saveText (saved "")
            Expect.isFalse (diags |> Array.exists isUnusedOpen) "The removed open should be gone"
          }
        ])
      // A server for each test: the second and third change its configuration.
      serverTestList "empty file" state config None (fun server ->
        [
          testCaseAsync "when the file becomes empty"
          <| async {
            let! doc = openWithUnusedOpen server
            use doc = doc
            let! diags = doc |> Document.changeTextTo ""
            Expect.isFalse (diags |> Array.exists isUnusedOpen) "An empty file has no unused open"
          }
        ])
      serverTestList "analyzer turned off" state config None (fun server ->
        [
          testCaseAsync "when the analyzer is turned off"
          <| async {
            let! doc = openWithUnusedOpen server
            use doc = doc

            do!
              doc
              |> changeConfig
                { config with
                    UnusedOpensAnalyzer = Some false
                }

            let! diags = doc |> Document.changeTextTo (sourceWithUnusedOpen + "let beta = 2\n")
            Expect.isFalse (diags |> Array.exists isUnusedOpen) "An analyzer that is off reports nothing"
          }
        ])
      serverTestList "file excluded" state config None (fun server ->
        [
          testCaseAsync "when the file is excluded"
          <| async {
            let! doc = openWithUnusedOpen server
            use doc = doc

            do!
              doc
              |> changeConfig
                { config with
                    UnusedOpensAnalyzerExclusions = Some [| ".*" |]
                }

            let! diags = doc |> Document.changeTextTo (sourceWithUnusedOpen + "let beta = 2\n")
            Expect.isFalse (diags |> Array.exists isUnusedOpen) "An excluded file has no diagnostics of the analyzer"
          }
        ])
    ]
