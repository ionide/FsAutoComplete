module Utils.Tests.Server

open System
open System.Threading
open System.Threading.Tasks
open Expecto
open Helpers
open FsAutoComplete
open FsAutoComplete.Lsp
open FsAutoComplete.LspHelpers
open Ionide.LanguageServerProtocol
open Ionide.LanguageServerProtocol.Types
open Utils.ServerTests
open Utils.Server
open Utils.Utils
open FsToolkit.ErrorHandling
open FSharpx.Control
open FsAutoComplete.LspHelpers
open FSharp.UMX

let private startWithOutcome (work: Async<'result>) =
  let completion =
    TaskCompletionSource<Choice<'result, exn, OperationCanceledException>>(
      TaskCreationOptions.RunContinuationsAsynchronously
    )

  Async.StartWithContinuations(
    work,
    (fun result -> completion.TrySetResult(Choice1Of3 result) |> ignore),
    (fun ex -> completion.TrySetResult(Choice2Of3 ex) |> ignore),
    (fun ex -> completion.TrySetResult(Choice3Of3 ex) |> ignore)
  )

  completion.Task

let private completesWithin (timeout: TimeSpan) (work: Task) =
  async {
    let! completed = Task.WhenAny([| work; Task.Delay timeout |]) |> Async.AwaitTask
    return Object.ReferenceEquals(completed, work)
  }

let private acknowledgedWaitTimeout = TimeSpan.FromSeconds 1.

let tests state =
  testList
    (nameof (Server))
    [
      testCaseAsync
        "pre-canceled acknowledged notification completes as canceled"
        (async {
          let notifications =
            Event<int * CancellationToken * TaskCompletionSource<unit> option>()

          let mutable handlerInvoked = false
          use _subscription = notifications.Publish.Subscribe(fun _ -> handlerInvoked <- true)
          use cts = new CancellationTokenSource()
          cts.Cancel()

          let completion =
            AcknowledgedNotification.triggerAndWait notifications 1 cts.Token
            |> startWithOutcome

          let! completed = completion |> completesWithin acknowledgedWaitTimeout
          Expect.isTrue completed "The acknowledged notification wait must observe cancellation"

          match completion.Result with
          | Choice3Of3 _ -> ()
          | Choice2Of3 ex -> failtestf "Expected cancellation, but got %s" ex.Message
          | Choice1Of3() -> failtest "Expected cancellation"

          Expect.isFalse handlerInvoked "A pre-canceled notification must not invoke its handler"
        })
      testCaseAsync
        "in-flight acknowledged notification completes as canceled"
        (async {
          let notifications =
            Event<int * CancellationToken * TaskCompletionSource<unit> option>()

          let handlerStarted =
            TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

          use _subscription =
            notifications.Publish.Subscribe(fun _ -> handlerStarted.TrySetResult() |> ignore)

          use cts = new CancellationTokenSource()

          let completion =
            AcknowledgedNotification.triggerAndWait notifications 1 cts.Token
            |> startWithOutcome

          let! started = handlerStarted.Task |> completesWithin acknowledgedWaitTimeout
          Expect.isTrue started "The notification handler must start before cancellation"
          cts.Cancel()

          let! completed = completion |> completesWithin acknowledgedWaitTimeout
          Expect.isTrue completed "The in-flight notification wait must observe cancellation"

          match completion.Result with
          | Choice3Of3 _ -> ()
          | Choice2Of3 ex -> failtestf "Expected cancellation, but got %s" ex.Message
          | Choice1Of3() -> failtest "Expected cancellation"
        })
      testCaseAsync
        "acknowledged diagnostic update returns the send failure"
        (async {
          let failure = InvalidOperationException "diagnostic send failed"
          let mutable sendCount = 0

          let send _ _ _ =
            async {
              if Interlocked.Increment(&sendCount) = 1 then
                return raise failure
            }

          use diagnostics = new DiagnosticCollection(send)
          let uri: DocumentUri = UMX.tag "file:///diagnostic-failure.fs"

          let firstCompletion =
            diagnostics.SetForAndWait(uri, "test", 1, [||]) |> startWithOutcome

          let! firstCompleted = firstCompletion |> completesWithin acknowledgedWaitTimeout
          Expect.isTrue firstCompleted "The acknowledged update must return the send failure"

          match firstCompletion.Result with
          | Choice2Of3 ex -> Expect.isTrue (Object.ReferenceEquals(ex, failure)) "The original send failure must return"
          | Choice3Of3 ex -> failtestf "Expected the send failure, but got cancellation: %s" ex.Message
          | Choice1Of3() -> failtest "Expected the send failure"

          let secondCompletion =
            diagnostics.SetForAndWait(uri, "test", 2, [||]) |> startWithOutcome

          let! secondCompleted = secondCompletion |> completesWithin acknowledgedWaitTimeout

          Expect.isTrue secondCompleted "The replacement diagnostics agent must process the next update"

          match secondCompletion.Result with
          | Choice1Of3() -> ()
          | Choice2Of3 ex -> failtestf "Expected the next update to succeed, but got %s" ex.Message
          | Choice3Of3 ex -> failtestf "Expected the next update to succeed, but got cancellation: %s" ex.Message
        })
      testCaseAsync
        "versioned empty updates preserve diagnostic version ordering"
        (async {
          let verify submitEmpty uri =
            async {
              let sent = ResizeArray<int option * Diagnostic[]>()
              let send _ version diagnostics = async { sent.Add(version, diagnostics) }
              use collection = new DiagnosticCollection(send)
              let diagnostic = Unchecked.defaultof<Diagnostic>

              do! collection.SetForAndWait(uri, "test", 3, [| diagnostic |])
              do! submitEmpty collection uri
              do! collection.SetForAndWait(uri, "test", 1, [| diagnostic |])

              Expect.hasLength sent 1 "Stale updates must not publish diagnostics"
              Expect.equal (fst sent[0]) (Some 3) "The newest diagnostic version must remain"
              Expect.hasLength (snd sent[0]) 1 "The newest diagnostics must remain"
            }

          do!
            verify
              (fun collection uri -> async { collection.SetFor(uri, "test", 2, [||]) })
              (UMX.tag "file:///diagnostic-post-version.fs")

          do!
            verify
              (fun collection uri -> collection.SetForAndWait(uri, "test", 2, [||]))
              (UMX.tag "file:///diagnostic-wait-version.fs")
        })
      testCaseAsync
        "a clear of a source that never reported drops a late older result until the document is reopened"
        (async {
          let sent = ResizeArray<int option * Diagnostic[]>()
          let send _ version diagnostics = async { sent.Add(version, diagnostics) }
          use collection = new DiagnosticCollection(send)
          let uri: DocumentUri = UMX.tag "file:///diagnostic-clear-nothing.fs"
          let diagnostic = Unchecked.defaultof<Diagnostic>

          // Emptied at version 10, then the check of version 9 finishes late.
          do! collection.ClearForAndWait(uri, "test", 10)
          Expect.isEmpty sent "Clearing a source that reported nothing sends nothing"
          do! collection.SetForAndWait(uri, "test", 9, [| diagnostic |])
          Expect.isEmpty sent "A result older than the clear must be dropped"

          // The document is opened again and starts again at version 1.
          collection.ReopenFor uri
          do! collection.SetForAndWait(uri, "test", 1, [| diagnostic |])

          Expect.hasLength sent 1 "The reopened document's diagnostics must be accepted"
          Expect.equal (fst sent[0]) (Some 1) "The reopened document's version must be sent"
        })
      testCaseAsync
        "a clear of a source that reported no diagnostics drops a late older result"
        (async {
          let sent = ResizeArray<int option * Diagnostic[]>()
          let send _ version diagnostics = async { sent.Add(version, diagnostics) }
          use collection = new DiagnosticCollection(send)
          let uri: DocumentUri = UMX.tag "file:///diagnostic-clear-empty.fs"
          let diagnostic = Unchecked.defaultof<Diagnostic>

          do! collection.SetForAndWait(uri, "test", 3, [||])
          do! collection.ClearForAndWait(uri, "test", 6)
          Expect.hasLength sent 1 "Clearing a source that shows nothing sends nothing"
          do! collection.SetForAndWait(uri, "test", 4, [| diagnostic |])

          Expect.hasLength sent 1 "A result older than the clear must be dropped"
        })
      testCaseAsync
        "a clear empties what a source reported and accepts the same version again"
        (async {
          let sent = ResizeArray<int option * Diagnostic[]>()
          let send _ version diagnostics = async { sent.Add(version, diagnostics) }
          use collection = new DiagnosticCollection(send)
          let uri: DocumentUri = UMX.tag "file:///diagnostic-clear-reported.fs"
          let diagnostic = Unchecked.defaultof<Diagnostic>

          do! collection.SetForAndWait(uri, "test", 2, [| diagnostic |])
          do! collection.ClearForAndWait(uri, "test", 3)
          do! collection.SetForAndWait(uri, "test", 1, [| diagnostic |])

          Expect.hasLength sent 2 "An older result must not come back after the clear"
          Expect.isEmpty (snd sent[1]) "The clear must send no diagnostics"

          // Turned on again without a change to the text.
          do! collection.SetForAndWait(uri, "test", 3, [| diagnostic |])
          Expect.hasLength sent 3 "A result for the cleared version must be accepted"
          Expect.hasLength (snd sent[2]) 1 "The re-enabled source's diagnostics must be sent"
        })
      testCase "a later batch for the same version replaces an earlier one"
      <| fun () ->
        let batches = AnalysisBatches()
        let file: string<LocalPath> = UMX.tag "/analysis-same-version.fs"
        // The analyzer was turned off and the unchanged text checked again.
        let earlier = batches.Start(file, 4)
        let later = batches.Start(file, 4)
        Expect.isTrue (batches.IsSuperseded(file, 4, earlier)) "The earlier batch must publish nothing"
        Expect.isFalse (batches.IsSuperseded(file, 4, later)) "The later batch must publish"
      testCase "a late batch for an older version replaces no batch"
      <| fun () ->
        let batches = AnalysisBatches()
        let file: string<LocalPath> = UMX.tag "/analysis-late-check.fs"
        // Two checks of version 6, then the check of version 5 finishes late.
        let first = batches.Start(file, 6)
        let second = batches.Start(file, 6)
        let late = batches.Start(file, 5)
        Expect.isTrue (batches.IsSuperseded(file, 6, first)) "The late batch must not bring the first one back"
        Expect.isFalse (batches.IsSuperseded(file, 6, second)) "The last batch for the newest version must publish"
        Expect.isTrue (batches.IsSuperseded(file, 5, late)) "A batch for an older version must publish nothing"
        let next = batches.Start(file, 7)
        Expect.isTrue (batches.IsSuperseded(file, 6, second)) "A batch for a newer version replaces it"
        Expect.isFalse (batches.IsSuperseded(file, 7, next)) "The batch for the newest version must publish"
      testCase "a forgotten file starts again"
      <| fun () ->
        let batches = AnalysisBatches()
        let file: string<LocalPath> = UMX.tag "/analysis-forgotten.fs"
        let closed = batches.Start(file, 10)
        batches.Forget file
        Expect.equal batches.Count 0 "A forgotten file must not be kept"
        Expect.isFalse (batches.IsSuperseded(file, 10, closed)) "Nothing replaced the batch of a forgotten file"
        // Reopened, at a lower version.
        let reopened = batches.Start(file, 1)
        Expect.isFalse (batches.IsSuperseded(file, 1, reopened)) "The reopened document's batch must publish"
        Expect.equal batches.Count 1 "Only the reopened document is kept"
      // The order a save produces, forced: its first batch is still analyzing when the second check of the same
      // version comes in and is analyzed to the end.
      testCaseAsync
        "a batch replaced while it analyzes does not notify"
        (async {
          let batches = AnalysisBatches()
          let file: string<LocalPath> = UMX.tag "/analysis-replaced-while-running.fs"
          let notified = ResizeArray<string>()
          let replacedSeenByFirst = ref false

          let firstAnalyzes =
            TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

          let release =
            TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

          let! first =
            batches.Run(
              file,
              4,
              (fun isSuperseded ->
                async {
                  firstAnalyzes.SetResult()
                  do! Async.AwaitTask release.Task
                  replacedSeenByFirst.Value <- isSuperseded ()
                }),
              async { lock notified (fun () -> notified.Add "first") }
            )
            |> Async.StartChild

          do! Async.AwaitTask firstAnalyzes.Task

          do!
            batches.Run(
              file,
              4,
              (fun isSuperseded ->
                async { Expect.isFalse (isSuperseded ()) "Nothing replaced the second batch while it analyzed" }),
              async { lock notified (fun () -> notified.Add "second") }
            )

          release.SetResult()
          do! first

          Expect.isTrue replacedSeenByFirst.Value "The first batch must see that it was replaced, and publish nothing"

          Expect.sequenceEqual
            notified
            [ "second" ]
            "Only the batch that replaced the first one must say that the version is analyzed"
        })
      testCaseAsync
        "a batch that nothing replaced notifies after its analysis"
        (async {
          let batches = AnalysisBatches()
          let file: string<LocalPath> = UMX.tag "/analysis-alone.fs"
          let steps = ResizeArray<string>()
          do! batches.Run(file, 1, (fun _ -> async { steps.Add "analyze" }), async { steps.Add "notify" })
          Expect.sequenceEqual steps [ "analyze"; "notify" ] "The notification must follow the analysis"
        })
      testCaseAsync
        "a failing clear does not stop the others"
        (async {
          let ran = ResizeArray<string>()
          let failures = ResizeArray<string>()
          let failure = InvalidOperationException "clear failed"

          do!
            [
              "first", async { ran.Add "first" }
              "failing", async { return raise failure }
              "cancelled", async { return raise (OperationCanceledException()) }
              "last", async { ran.Add "last" }
            ]
            |> AnalyzerClears.runEach (fun name e ->
              failures.Add name

              if name = "failing" then
                Expect.isTrue (Object.ReferenceEquals(e, failure)) "The failure must be passed on")

          Expect.sequenceEqual ran [ "first"; "last" ] "The clears after a failure must run"
          Expect.sequenceEqual failures [ "failing"; "cancelled" ] "Each failure must be reported by name"
        })
      testList
        "no root path"
        [
          testList
            "can get diagnostics"
            [
              let config =
                { defaultConfigDto with
                    UnusedOpensAnalyzer = Some false
                    UnusedDeclarationsAnalyzer = Some false
                    SimplifyNameAnalyzer = Some false
                }

              serverTestList "no analyzers" state config None (fun server ->
                [
                  testCaseAsync
                    "can get nothing wrong"
                    (async {
                      let! (doc, diags) = server |> Server.createUntitledDocument ""
                      use doc = doc
                      Expect.isEmpty diags "There should be no diagnostics"

                      for i in 1..5 do
                        let! diags = doc |> Document.changeTextTo (string i)
                        Expect.isEmpty diags "There should be no diagnostics"
                    })
                  testCaseAsync
                    "can get single error"
                    (async {
                      let! (doc, diags) = server |> Server.createUntitledDocument "let foo = notdefined"
                      use doc = doc
                      Expect.hasLength diags 1 "There should be 1 error"
                      Expect.exists diags (fun d -> d.Message.Contains "notdefined") ""
                      let! diags = doc |> Document.changeTextTo "let bar = doesnotexist"
                      Expect.hasLength diags 1 "There should be 1 error"
                      Expect.exists diags (fun d -> d.Message.Contains "doesnotexist") ""
                      let! diags = doc |> Document.changeTextTo "let baz = nope"
                      Expect.hasLength diags 1 "There should be 1 error"
                      Expect.exists diags (fun d -> d.Message.Contains "nope") ""
                    })
                  testCaseAsync
                    "can get multiple errors"
                    (async {
                      let source = "let foo = {0}\nlet bar = {1}\nlet baz = {2}"
                      let names = [| "notdefined"; "doesnotexist"; "nope" |]
                      let fnames i = names |> Array.map (fun n -> sprintf "%s%i" n i)
                      let fsource i = String.Format(source, fnames i |> Seq.cast<obj> |> Seq.toArray)

                      let! (doc, diags) = server |> Server.createUntitledDocument (fsource 0)
                      use doc = doc
                      Expect.hasLength diags (names.Length) ""

                      for name in fnames 0 do
                        Expect.exists diags (fun d -> d.Message.Contains name) ""

                      for i in 1..2 do
                        let! diags = doc |> Document.changeTextTo (fsource i)
                        Expect.hasLength diags (names.Length) ""

                        for name in fnames i do
                          Expect.exists diags (fun d -> d.Message.Contains name) ""
                    })
                ])

              let config =
                { defaultConfigDto with
                    UnusedOpensAnalyzer = Some false
                    UnusedDeclarationsAnalyzer = Some true
                    SimplifyNameAnalyzer = Some false
                }

              serverTestList "just unused decl analyzer" state config None (fun server ->
                [
                  testCaseAsync "can get nothing wrong"
                  <| (async {
                    let! (doc, diags) = server |> Server.createUntitledDocument ""
                    use doc = doc
                    Expect.isEmpty diags "There should be no diagnostics"

                    for i in 1..5 do
                      let! diags = doc |> Document.changeTextTo (string i)
                      Expect.isEmpty diags "There should be no diagnostics"
                  })
                  testCaseAsync
                    "can get diags for single line"
                    (async {
                      let! (doc, diags) = server |> Server.createUntitledDocument "let foo = notdefined"
                      use doc = doc
                      Expect.hasLength diags 2 ""
                      Expect.exists diags (fun d -> d.Message.Contains "notdefined") ""
                      Expect.exists diags (fun d -> d.Message = "This value is unused") ""
                      let! diags = doc |> Document.changeTextTo "let bar = doesnotexist"
                      Expect.hasLength diags 2 ""
                      Expect.exists diags (fun d -> d.Message.Contains "doesnotexist") ""
                      Expect.exists diags (fun d -> d.Message = "This value is unused") ""
                      let! diags = doc |> Document.changeTextTo "let baz = nope"
                      Expect.hasLength diags 2 ""
                      Expect.exists diags (fun d -> d.Message.Contains "nope") ""
                      Expect.exists diags (fun d -> d.Message = "This value is unused") ""
                    })
                  testCaseAsync
                    "can get diags for multiple lines"
                    (async {
                      let nVars = 3
                      let values i = Array.init nVars (sprintf "someValue%i%i" i)
                      let source i = values i |> Seq.mapi (sprintf "let var%i = %s") |> String.concat "\n"

                      let! (doc, diags) = server |> Server.createUntitledDocument (source 0)
                      use doc = doc
                      Expect.hasLength diags (nVars * 2) ""

                      values 0
                      |> Array.iteri (fun i name ->
                        Expect.exists diags (fun d -> d.Message.Contains name) $"No diags with name {name}"

                        Expect.exists
                          diags
                          (fun d -> d.Message = "This value is unused" && d.Range.Start.Line = uint32 i)
                          $"No unused value error in line {i}")

                      for i in 1..2 do
                        let! diags = doc |> Document.changeTextTo (source i)
                        Expect.hasLength diags (nVars * 2) ""

                        values i
                        |> Array.iteri (fun i name ->
                          Expect.exists diags (fun d -> d.Message.Contains name) $"No diags with name {name}"

                          Expect.exists
                            diags
                            (fun d -> d.Message = "This value is unused" && d.Range.Start.Line = uint32 i)
                            $"No unused value error in line {i}")
                    })
                ])

              let config =
                { defaultConfigDto with
                    UnusedOpensAnalyzer = Some true
                    UnusedDeclarationsAnalyzer = Some true
                    SimplifyNameAnalyzer = Some true
                }

              serverTestList "three analyzers" state config None (fun server ->
                [
                  testCaseAsync
                    "can get nothing wrong"
                    (async {
                      let! (doc, diags) = server |> Server.createUntitledDocument ""
                      use doc = doc
                      Expect.isEmpty diags "There should be no diagnostics"

                      for i in 1..5 do
                        let! diags = doc |> Document.changeTextTo (string i)
                        Expect.isEmpty diags "There should be no diagnostics"
                    })
                  testCaseAsync
                    "can get all diags"
                    (async {
                      let source = "open System\nlet foo = bar\nSystem.String.Empty |> ignore"
                      let! (doc, diags) = server |> Server.createUntitledDocument source
                      use doc = doc

                      Expect.hasLength diags 4 ""
                      Expect.exists diags (fun d -> d.Message = "Unused open statement" && d.Range.Start.Line = 0u) ""
                      Expect.exists diags (fun d -> d.Message = "This value is unused" && d.Range.Start.Line = 1u) ""
                      Expect.exists diags (fun d -> d.Message.Contains "bar" && d.Range.Start.Line = 1u) ""

                      Expect.exists
                        diags
                        (fun d -> d.Message = "This qualifier is redundant" && d.Range.Start.Line = 2u)
                        ""


                      let source =
                        "open System.Collections\nlet baz = foo\nSystem.Collections.Generic.List() |> ignore"

                      let! diags = doc |> Document.changeTextTo source

                      Expect.hasLength diags 4 ""
                      Expect.exists diags (fun d -> d.Message = "Unused open statement" && d.Range.Start.Line = 0u) ""
                      Expect.exists diags (fun d -> d.Message = "This value is unused" && d.Range.Start.Line = 1u) ""
                      Expect.exists diags (fun d -> d.Message.Contains "foo" && d.Range.Start.Line = 1u) ""

                      Expect.exists
                        diags
                        (fun d -> d.Message = "This qualifier is redundant" && d.Range.Start.Line = 2u)
                        ""


                      let source =
                        "open System.Diagnostics\nlet bar = baz\nSystem.Diagnostics.Debugger.IsAttached"

                      let! diags = doc |> Document.changeTextTo source

                      Expect.hasLength diags 4 ""
                      Expect.exists diags (fun d -> d.Message = "Unused open statement" && d.Range.Start.Line = 0u) ""
                      Expect.exists diags (fun d -> d.Message = "This value is unused" && d.Range.Start.Line = 1u) ""
                      Expect.exists diags (fun d -> d.Message.Contains "baz" && d.Range.Start.Line = 1u) ""

                      Expect.exists
                        diags
                        (fun d -> d.Message = "This qualifier is redundant" && d.Range.Start.Line = 2u)
                        ""
                    })
                ])
            ]

          testList
            "untitled document"
            [
              serverTestList
                "untitled counter in server for createUntitledDocument"
                state
                defaultConfigDto
                None
                (fun server ->
                  [
                    testCaseAsync
                      "creating document increases untitled counter"
                      (async {
                        let! actualServer = server
                        let preCounter = actualServer.UntitledCounter
                        let! (doc, _) = server |> Server.createUntitledDocument ""
                        use _doc = doc
                        let postCounter = actualServer.UntitledCounter

                        Expect.isGreaterThan postCounter preCounter "Untitled Counter should increase"
                      })
                    testCaseAsync
                      "separate servers allocate separate untitled document URIs"
                      (async {
                        let firstServer = Server.create None defaultConfigDto state
                        let secondServer = Server.create None defaultConfigDto state
                        let! (firstDocument, _) = firstServer |> Server.createUntitledDocument ""
                        let! (secondDocument, _) = secondServer |> Server.createUntitledDocument ""
                        let firstUri = firstDocument.Uri
                        let secondUri = secondDocument.Uri

                        do! firstDocument |> Document.close
                        do! secondDocument |> Document.close
                        do! firstServer |> Server.shutdown
                        do! secondServer |> Server.shutdown

                        Expect.notEqual firstUri secondUri "Separate servers must not reuse an untitled document URI"
                      })
                    testCaseAsync
                      "creating multiple documents increases untitled counter"
                      (async {
                        let getCounter server = server |> Async.map (fun s -> s.UntitledCounter)

                        let! preCounter = getCounter server
                        let mutable preCounter = preCounter

                        for _ in 1..5 do
                          let! (doc, _) = server |> Server.createUntitledDocument ""
                          use _doc = doc
                          let! postCounter = getCounter server
                          Expect.isGreaterThan postCounter preCounter "Untitled Counter should increase"
                          preCounter <- postCounter
                      })
                  ])

              serverTestList "document version" state defaultConfigDto None (fun server ->
                [
                  testCaseAsync
                    "changing document text increases document version"
                    (async {
                      let! (doc, _) = server |> Server.createUntitledDocument ""
                      let preVersion = doc.Version
                      let! _ = doc |> Document.changeTextTo "42"
                      let postVersion = doc.Version

                      Expect.isGreaterThan postVersion preVersion "Document Version should increase"
                    })
                  testCaseAsync
                    "changing document text multiple times should always increase document version"
                    (async {
                      let! (doc, _) = server |> Server.createUntitledDocument ""
                      let mutable preVersion = doc.Version

                      for _ in 1..5 do
                        let! _ = doc |> Document.changeTextTo ""
                        let postVersion = doc.Version
                        Expect.isGreaterThan postVersion preVersion "Document Version should increase"
                        preVersion <- postVersion
                    })
                ])
            ]
        ]

      testList
        "with root path"
        [
          let inTestCases name =
            System.IO.Path.Combine(__SOURCE_DIRECTORY__, "..", "TestCases", "ServerTests", name)
            |> Some

          let noAnalyzersConfig =
            { defaultConfigDto with
                UnusedOpensAnalyzer = Some false
                UnusedDeclarationsAnalyzer = Some false
                SimplifyNameAnalyzer = Some false
            }

          let allAnalyzersConfig =
            { defaultConfigDto with
                UnusedOpensAnalyzer = Some true
                UnusedDeclarationsAnalyzer = Some true
                SimplifyNameAnalyzer = Some true
            }

          serverTestList
            "dir with just a script and no analyzers"
            state
            noAnalyzersConfig
            (inTestCases "JustScript")
            (fun server ->
              [
                testCaseAsync
                  "can load script file"
                  (async {
                    let! (doc, diags) = server |> Server.openDocument "Script.fsx"
                    use _doc = doc

                    Expect.hasLength diags 1 "Should be one diagnostics"
                    let diag = diags |> Array.head

                    Expect.stringContains
                      diag.Message
                      "The value or constructor 'bar' is not defined."
                      "Should be not defined error"

                    Expect.equal diag.Range.Start.Line 0u "Error should be in line 1"
                  })
                testCaseAsync
                  "can load script file again"
                  (async {
                    let! (doc, diags) = server |> Server.openDocument "Script.fsx"
                    use _doc = doc

                    Expect.hasLength diags 1 "Should be one diagnostics"
                    let diag = diags |> Array.head

                    Expect.stringContains
                      diag.Message
                      "The value or constructor 'bar' is not defined."
                      "Should be not defined error"

                    Expect.equal diag.Range.Start.Line 0u "Error should be in line 1"
                  })
              ])

          serverTestList
            "dir with just a script and all anaylzers"
            state
            allAnalyzersConfig
            (inTestCases "JustScript")
            (fun server ->
              [
                testCaseAsync
                  "can load script file"
                  (async {
                    let! (doc, diags) = server |> Server.openDocument "Script.fsx"
                    use _doc = doc

                    Expect.exists
                      diags
                      (fun diag ->
                        diag.Message.Contains "The value or constructor 'bar' is not defined."
                        && diag.Range.Start.Line = 0u)
                      "Should be not defined error"

                    Expect.exists
                      diags
                      (fun diag -> diag.Message.Contains "This value is unused" && diag.Range.Start.Line = 0u)
                      "Should be unused value"
                  })
                testCaseAsync
                  "can load script file again"
                  (async {
                    let! (doc, diags) = server |> Server.openDocument "Script.fsx"
                    use _doc = doc

                    Expect.exists
                      diags
                      (fun diag ->
                        diag.Message.Contains "The value or constructor 'bar' is not defined."
                        && diag.Range.Start.Line = 0u)
                      "Should be not defined error"

                    Expect.exists
                      diags
                      (fun diag -> diag.Message.Contains "This value is unused" && diag.Range.Start.Line = 0u)
                      "Should be unused value"
                  })
              ])

          testSequenced
          <| testList
            "contesting"
            [
              let projectDir = inTestCases "Project"

              serverTestList "dir with project and no analyzers" state noAnalyzersConfig projectDir (fun server ->
                [
                  testCaseAsync
                    "can load file in project"
                    (async {
                      let! (doc, diags) = server |> Server.openDocument "Other.fs"
                      use _doc = doc

                      Expect.hasLength diags 1 "Should be one diagnostics"
                      let diag = diags |> Array.head

                      Expect.stringContains
                        diag.Message
                        "The value or constructor 'otherBar' is not defined."
                        "Should be not defined error"

                      Expect.equal diag.Range.Start.Line 5u "Error should be in line 6"
                    })
                  testCaseAsync
                    "can load file in project again"
                    (async {
                      let! (doc, diags) = server |> Server.openDocument "Other.fs"
                      use _doc = doc

                      Expect.hasLength diags 1 "Should be one diagnostics"
                      let diag = diags |> Array.head

                      Expect.stringContains
                        diag.Message
                        "The value or constructor 'otherBar' is not defined."
                        "Should be not defined error"

                      Expect.equal diag.Range.Start.Line 5u "Error should be in line 6"
                    })
                  testCaseAsync
                    "can load other file in project"
                    (async {
                      let! (doc, diags) = server |> Server.openDocument "Program.fs"
                      use _doc = doc

                      Expect.hasLength diags 1 "Should be one diagnostics"
                      let diag = diags |> Array.head

                      Expect.stringContains
                        diag.Message
                        "The value or constructor 'programBar' is not defined."
                        "Should be not defined error"

                      Expect.equal diag.Range.Start.Line 4u "Error should be in line 5"
                    })
                ])

              serverTestList "dir with project and all analyzers" state allAnalyzersConfig projectDir (fun server ->
                [
                  testCaseAsync
                    "can load file in project"
                    (async {
                      let! (doc, diags) = server |> Server.openDocument "Other.fs"
                      use _doc = doc

                      Expect.hasLength diags 1 "Should be one diagnostics"
                      let diag = diags |> Array.head

                      Expect.stringContains
                        diag.Message
                        "The value or constructor 'otherBar' is not defined."
                        "Should be not defined error"

                      Expect.equal diag.Range.Start.Line 5u "Error should be in line 6"
                    })
                  testCaseAsync
                    "can load file in project again"
                    (async {
                      let! (doc, diags) = server |> Server.openDocument "Other.fs"
                      use _doc = doc

                      Expect.hasLength diags 1 "Should be one diagnostics"
                      let diag = diags |> Array.head

                      Expect.stringContains
                        diag.Message
                        "The value or constructor 'otherBar' is not defined."
                        "Should be not defined error"

                      Expect.equal diag.Range.Start.Line 5u "Error should be in line 6"
                    })
                  testCaseAsync
                    "can load other file in project"
                    (async {
                      let! (doc, diags) = server |> Server.openDocument "Program.fs"
                      use _doc = doc

                      Expect.exists
                        diags
                        (fun diag ->
                          diag.Message.Contains "The value or constructor 'programBar' is not defined."
                          && diag.Range.Start.Line = 4u)
                        "Should be not defined error"
                      // `argv`
                      Expect.exists
                        diags
                        (fun diag -> diag.Message.Contains "This value is unused" && diag.Range.Start.Line = 11u)
                        "Should be unused value"

                      Expect.exists
                        diags
                        (fun diag -> diag.Message.Contains "Unused open statement" && diag.Range.Start.Line = 2u)
                        "Should be unused open"
                    })
                ])
            ]
        ]

      testList
        "Waiting for diagnostics"
        [
          let allAnalyzersConfig =
            { defaultConfigDto with
                UnusedOpensAnalyzer = Some true
                UnusedDeclarationsAnalyzer = Some true
                SimplifyNameAnalyzer = Some true
            }

          serverTestList "waitForLatestDiagnostics" state allAnalyzersConfig None (fun server ->
            [
              // `Document.waitForLatestDiagnostics` is crucial for success of tests: Must wait for newest, current Diagnostics, but ignore diags from previous parses.
              // Issues:
              // * must ignore old events
              // * multiple `publishDiagnostics` for each parse

              // Test in here: a script with a lot of Analyzer Diagnostics:
              //  Analyzers are checked after F# Compiler Checking is done (-> already one `publishDiagnostics`)
              //  After analyzers `documentAnalyzed` gets sent. But might arrive before analyzer diags.

              let genSource
                nCompilerErrorsPerRepeat
                nUnusedOpensPerRepeat
                nUnusedDeclsPerRepeat
                nSimplifyNamesPerRepeat
                repeats
                identifier
                =
                // generate source with lots of Analyzer Diagnostics (and F# compiler errors)
                // identifier to force some textual changes
                let nss =
                  [|
                    "System"
                    "System.Diagnostics"
                    "System.Text"
                    "System.Text.RegularExpressions"
                    "System.Threading"
                    "System.Runtime"
                    "FSharp.Control"
                    "FSharp.Linq"
                    "FSharp.Quotations"
                    "FSharp.Reflection"
                  |]

                let tys =
                  [|
                    "System.String"
                    "System.Index"
                    "System.Int32"
                    "System.Random"
                    "System.Guid"
                    "System.Text.RegularExpressions.Regex"
                    "System.Text.RegularExpressions.Match"
                    "System.Text.StringBuilder"
                    "System.Diagnostics.TraceLevel"
                    "System.Diagnostics.Stopwatch"
                  |]

                let lines =
                  [
                    $"// {identifier}"
                    for i in 1..repeats do
                      $"// Rep {i}"

                      for j in 1..nUnusedOpensPerRepeat do
                        let o = Array.get nss ((j - 1) % nss.Length)
                        $"open {o}"

                      for j in 1..nUnusedDeclsPerRepeat do
                        $"let {identifier}Rep{i}Val{j} = 0"

                      // note: requires at least 4 UnusedOpens (to `open ...` required for Simplify Name)
                      for j in 1..nSimplifyNamesPerRepeat do
                        let ty = Array.get tys ((j - 1) % tys.Length)
                        $"let _{identifier}Rep{i}F{j} (v: {ty}) = v"

                      // `let _identifier = value`:
                      // * value not defined
                      // * no unused warning because `_`
                      for j in 1..nCompilerErrorsPerRepeat do
                        $"let _{identifier}ErrorRep{i}Val{j} = valueRep{i}Val{j}"

                      ""
                  ]

                String.concat "\n" lines

              testCaseAsync
                "lots of diagnostics for all analyzers"
                (async {
                  // count for each: n * repeats
                  let nCompilerErrorsPerRepeat = 3
                  let nUnusedOpensPerRepeat = 7
                  let nUnusedDeclsPerRepeat = 5
                  let nSimplifyNamesPerRepeat = 9

                  let calcExpected repeats =
                    {|
                      UnusedOpens = nUnusedOpensPerRepeat * repeats
                      UnusedDecls = nUnusedDeclsPerRepeat * repeats
                      SimplifyNames = nSimplifyNamesPerRepeat * repeats
                      CompilerErrors = nCompilerErrorsPerRepeat * repeats
                    |}

                  let repeats = 2

                  let source =
                    genSource
                      nCompilerErrorsPerRepeat
                      nUnusedOpensPerRepeat
                      nUnusedDeclsPerRepeat
                      nSimplifyNamesPerRepeat
                      repeats
                      "init"

                  let! (doc, diags) = server |> Server.createUntitledDocument source
                  use doc = doc

                  let checkDiags repeats loop diags =
                    let expected = calcExpected repeats

                    let groups =
                      diags
                      |> Array.map (fun (d: Diagnostic) ->
                        // simplify `The value or constructor 'value' is not defined.` error (contains names and recommendations)
                        match d.CodeAsString with
                        | Some "39" -> "The value or constructor is not defined"
                        | _ -> d.Message)
                      |> Array.countBy id
                      |> Map.ofArray

                    let count message = groups |> Map.tryFind message |> Option.defaultValue 0

                    let actual =
                      {|
                        UnusedOpens = count "Unused open statement"
                        UnusedDecls = count "This value is unused"
                        SimplifyNames = count "This qualifier is redundant"
                        CompilerErrors = count "The value or constructor is not defined"
                      |}

                    // exact count isn't actually that important because each analyzers sends all its diags together.
                    // important part is just: has arrived -> `waitForLatestDiagnostics` waited long enough for all diags
                    Expect.equal actual expected $"Incorrect dags in loop {loop}"

                  checkDiags repeats 0 diags

                  for i in 1..5 do
                    let repeats = repeats + i // to get different numbers of diagnostics

                    let source =
                      genSource
                        nCompilerErrorsPerRepeat
                        nUnusedOpensPerRepeat
                        nUnusedDeclsPerRepeat
                        nSimplifyNamesPerRepeat
                        repeats
                        $"loop{i}"

                    let! diags = doc |> Document.changeTextTo source
                    checkDiags repeats i diags
                })

              testCaseAsync
                "diagnostics for some analyzers"
                (async {
                  let checkDiags (unusedOpen, unusedValue, simplifyName) (diags: Diagnostic[]) =
                    let actual =
                      {|
                        UnusedOpen = diags |> Array.exists (fun d -> d.Message = "Unused open statement")
                        UnusedDecl = diags |> Array.exists (fun d -> d.Message = "This value is unused")
                        SimplifyName = diags |> Array.exists (fun d -> d.Message = "This qualifier is redundant")
                      |}

                    let expected =
                      {|
                        UnusedOpen = unusedOpen
                        UnusedDecl = unusedValue
                        SimplifyName = simplifyName
                      |}

                    Expect.equal actual expected "Should contain correct diagnostics"

                  let source =
                    Text.trimTripleQuotation
                      """
open System
open System.Diagnostics
open System.Text

let x = 1
let y = 2
let z = 3
        """

                  let! (doc, diags) = server |> Server.createUntitledDocument source
                  use doc = doc
                  checkDiags (true, true, false) diags

                  let source =
                    Text.trimTripleQuotation
                      """
let x = 1
let y = 2
let z = 3
        """

                  let! diags = doc |> Document.changeTextTo source
                  checkDiags (false, true, false) diags

                  let source =
                    Text.trimTripleQuotation
                      """
open System
open System.Diagnostics
open System.Text

()
        """

                  let! diags = doc |> Document.changeTextTo source
                  checkDiags (true, false, false) diags

                  let source =
                    Text.trimTripleQuotation
                      """
open System
open System.Diagnostics
open System.Text

let _f (v: System.String) = v
        """

                  let! diags = doc |> Document.changeTextTo source
                  checkDiags (true, false, true) diags

                  let source =
                    Text.trimTripleQuotation
                      """
open System
open System.Diagnostics
open System.Text

let f (v: System.String) = ()

        """

                  let! diags = doc |> Document.changeTextTo source
                  checkDiags (true, true, true) diags

                  let source = "()"
                  let! diags = doc |> Document.changeTextTo source
                  checkDiags (false, false, false) diags
                })
            ])
        ]

      testList
        "timing"
        [
          let allAnalyzersConfig =
            { defaultConfigDto with
                UnusedOpensAnalyzer = Some true
                UnusedDeclarationsAnalyzer = Some true
                SimplifyNameAnalyzer = Some true
            }

          let mkSource (msg: string) =
            Text.trimTripleQuotation
              $"""
open System

// {msg}
let foo = "bar"
let bar = 42
let (x,y,z) = (1,2,3) // {msg}

let f1 (v: string) = sprintf "Hello %%s" v
let f2 v = sprintf "Hello %%s"  // {msg}

f1 foo
// {msg}
f2 "bar" |> ignore
    """

          serverTestList "server" state allAnalyzersConfig None (fun server ->
            [
              testList
                "single parse"
                [
                  testCaseAsync "single parse"
                  <| async {
                    let! (doc, _) = server |> Server.createUntitledDocument (mkSource "single parse")
                    use _doc = doc
                    ()
                  }
                ]
              testList
                "parse of same document"
                [
                  testCaseAsync "single doc"
                  <| async {
                    let! (doc, _) = server |> Server.createUntitledDocument (mkSource "0 parse")
                    use doc = doc

                    for i in 1..5 do
                      let! _ = doc |> Document.changeTextTo (mkSource $"Parse {i}")
                      ()

                    ()
                  }
                ]
              testList
                "parse in different documents"
                [
                  for i in 0..5 do
                    testCaseAsync $"doc {i}"
                    <| async {
                      let! (doc, _) = server |> Server.createUntitledDocument (mkSource "parse {i}")
                      use _doc = doc
                      ()
                    }
                ]
            ])
        ]

      testList
        "Document"
        [
          serverTestList "no root path without analyzers" state defaultConfigDto None (fun server ->
            [
              testCaseAsync "can create Document by absolute path without root path"
              <| async {
                let relativePath = "../TestCases/ServerTests/JustScript/Script.fsx"

                let absolutePath =
                  System.IO.Path.GetFullPath(System.IO.Path.Combine(__SOURCE_DIRECTORY__, relativePath))

                let! (doc, _) = server |> Server.openDocument absolutePath
                use _doc = doc
                ()
              }

              testCaseAsync "reopened document uses a new version"
              <| async {
                let relativePath = "../TestCases/ServerTests/JustScript/Script.fsx"

                let absolutePath =
                  System.IO.Path.GetFullPath(System.IO.Path.Combine(__SOURCE_DIRECTORY__, relativePath))

                let! (firstDocument, _) = server |> Server.openDocument absolutePath
                let firstVersion = firstDocument.Version
                do! firstDocument |> Document.close

                let! (secondDocument, _) = server |> Server.openDocument absolutePath
                use _secondDocument = secondDocument
                Expect.isGreaterThan secondDocument.Version firstVersion "A reopened document must use a new version"
              }

              let mutable docState =
                {|
                  Uri = ""
                  Version = -1
                  CallCounter = 0
                |}

              let getDoc server =
                async {
                  let text =
                    Text.trimTripleQuotation
                      """
          let bar = "hello world"
          let foo = System.String.
        """

                  let! (doc, diags) = server |> Server.createUntitledDocument text

                  docState <-
                    {|
                      Uri = doc.Uri
                      Version = doc.Version
                      // tracks how often `getDoc` was called
                      CallCounter = docState.CallCounter + 1
                    |}

                  return (doc, diags)
                }

              documentTestList "multiple actions on single document" server getDoc (fun doc ->
                [
                  testCaseAsync "doc is doc returned from getDocument"
                  <| async {
                    let! (doc, _) = doc
                    Expect.equal (doc.Uri, doc.Version) (docState.Uri, docState.Version) "Should be same doc"
                    Expect.equal docState.CallCounter 1 "getDocument should only be called once"
                  }
                  testCaseAsync "doc stays same"
                  <| async {
                    let! (doc, _) = doc
                    Expect.equal (doc.Uri, doc.Version) (docState.Uri, docState.Version) "Should be same doc"
                    Expect.equal docState.CallCounter 1 "getDocument should only be called once"
                  }
                  let completionAt pos (doc: Document) =
                    async {
                      let ps: CompletionParams =
                        {
                          TextDocument = doc.TextDocumentIdentifier
                          Position = pos
                          Context = None
                          WorkDoneToken = None
                          PartialResultToken = None
                        }

                      let! res = doc.Server.Server.TextDocumentCompletion ps
                      Expect.isOk res "Should be ok result"
                      return res |> Result.defaultWith (fun _ -> failtest "unreachable")
                    }

                  testCaseAsync "can get completions"
                  <| async {
                    let! (doc, _) = doc
                    let! completions = doc |> completionAt { Line = 1u; Character = 24u }
                    Expect.isSome completions "Should be some completions"
                    let (CompletionItems completions) = completions.Value
                    Expect.isNonEmpty completions "Should be completions"

                    Expect.exists
                      completions
                      (fun i -> i.Label = "IsNullOrWhiteSpace")
                      "Should have `IsNullOrWhiteSpace` completion"
                  }

                  testCaseAsync "can get completions again"
                  <| async {
                    let! (doc, _) = doc
                    let! completions = doc |> completionAt { Line = 1u; Character = 24u }
                    Expect.isSome completions "Should be some completions"
                    let (CompletionItems completions) = completions.Value
                    Expect.isNonEmpty completions "Should be completions"

                    Expect.exists
                      completions
                      (fun i -> i.Label = "IsNullOrWhiteSpace")
                      "Should have `IsNullOrWhiteSpace` completion"
                  }

                  testCaseAsync "can get signature help"
                  <| async {
                    let! (doc, _) = doc

                    let ps: HoverParams =
                      {
                        TextDocument = doc.TextDocumentIdentifier
                        Position = { Line = 0u; Character = 6u }
                        WorkDoneToken = None
                      }

                    let! res = doc.Server.Server.TextDocumentHover ps
                    Expect.isOk res "Should have hover data"
                  }

                  testCaseAsync "doc is still same"
                  <| async {
                    let! (doc, _) = doc
                    Expect.equal (doc.Uri, doc.Version) (docState.Uri, docState.Version) "Should be same doc"
                    Expect.equal docState.CallCounter 1 "getDocument should only be called once"
                  }
                ])
            ])
        ]
    ]
