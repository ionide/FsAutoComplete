module FsAutoComplete.Tests.AnalyzerDiagnosticsClearingTests

open System
open Expecto
open FSharp.Control.Reactive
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

/// Every built-in analyzer, so that a batch takes a while and a save's second check starts while it runs.
let private allAnalyzers =
  { config with
      UnusedDeclarationsAnalyzer = Some true
      SimplifyNameAnalyzer = Some true
      UnnecessaryParenthesesAnalyzer = Some true
  }

/// A.fs of the project with `body` in its module, and enough code to keep the analyzers busy.
let private saved (body: string) =
  let filler =
    [
      for i in 1..2000 -> $"    let value{i} = (System.String.Concat(\"a\", string {i}))\n"
    ]
    |> String.concat ""

  $"namespace SameProject\n\nmodule A =\n{body}{filler}    let hello name = printfn \"Hello %%s\" name\n"

/// Milliseconds. A save of the file above takes a few seconds on a loaded machine.
let private saveLimit = 20000

let tests state =
  testList
    "analyzer diagnostics are cleared"
    [
      // A save checks the file twice at one version: as the open file, and with the files that depend on it. The
      // second batch replaces the first, which must then not say that the version is analyzed.
      serverTestListForPreparedProjects "saved file" state allAnalyzers (Some sameProjectRoot) (fun server ->
        [
          testCaseAsync "fsharp/documentAnalyzed after a save comes with the diagnostics"
          <| async {
            let! (doc, _) = server |> Server.openDocument "A.fs"
            use doc = doc

            // The diagnostics the client has at each fsharp/documentAnalyzed, taken when the notification arrives:
            // Document.saveText returns a moment later, and by then late diagnostics may be in.
            let gate = obj ()
            let latest = ref [||]
            let published = ref 0
            let atAnalyzed = ResizeArray<Diagnostic[]>()

            use _diagnostics =
              doc
              |> Document.diagnosticsStream
              |> Observable.subscribe (fun diags ->
                lock gate (fun () ->
                  latest.Value <- diags
                  published.Value <- published.Value + 1))

            use _analyzed =
              doc
              |> Document.analyzedStream
              |> Observable.subscribe (fun _ -> lock gate (fun () -> atAnalyzed.Add latest.Value))

            // A save may be answered twice, once for each of its checks. Waits until no more notifications come, so
            // that a late one is not taken for the answer to the next save.
            let rec settle () =
              async {
                let before = lock gate (fun () -> atAnalyzed.Count)
                do! Async.Sleep 300

                if lock gate (fun () -> atAnalyzed.Count) <> before then
                  return! settle ()
              }

            let clock = Diagnostics.Stopwatch.StartNew()
            let seconds = ResizeArray<string>()

            // Each save has its own limit, below the limit of the test, so that a failure tells a save that got no
            // answer from saves that were all slow.
            let saveAndTakeFirst text =
              async {
                do! settle ()

                let before, publishedBefore =
                  lock gate (fun () -> atAnalyzed.Count, published.Value)

                let started = clock.Elapsed

                try
                  let! save =
                    Async.StartChild(doc |> Document.saveText text |> Async.Ignore, saveLimit)

                  do! save
                with :? TimeoutException ->
                  let analyzed, diagnostics =
                    lock gate (fun () -> atAnalyzed.Count - before, published.Value - publishedBefore)

                  let earlier = String.Join(", ", seconds)

                  failtest
                    $"Save {seconds.Count + 1} got no fsharp/documentAnalyzed in {saveLimit / 1000} s. Since that save: {analyzed} fsharp/documentAnalyzed (any version), {diagnostics} textDocument/publishDiagnostics. The test started {started.TotalSeconds:F1} s before the save; earlier saves took (s): {earlier}"

                seconds.Add((clock.Elapsed - started).TotalSeconds.ToString "F1")
                return lock gate (fun () -> atAnalyzed[before])
              }

            for round in 1..2 do
              let! diags = saveAndTakeFirst (saved "    open System.Text\n")
              Expect.exists diags isUnusedOpen $"Save {round}: the new unused open should be reported"
              let! diags = saveAndTakeFirst (saved "")
              Expect.isFalse (diags |> Array.exists isUnusedOpen) $"Save {round}: the removed open should be gone"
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
