namespace FsAutoComplete.Lsp


open System
open System.IO
open System.Threading
open System.Threading.Tasks
open FsAutoComplete
open FsAutoComplete.LspHelpers
open FsAutoComplete.Logging
open Ionide.LanguageServerProtocol
open Ionide.LanguageServerProtocol.Types
open FsToolkit.ErrorHandling
open FSharp.UMX
open CliWrap


module ErrorMsgUtils =
  let formatLineLookErr
    (x:
      {|
        FileName: string<LocalPath>
        Position: FcsPos
      |})
    =
    let position = fcsPosToLsp x.Position
    $"No line in {x.FileName} at position {position}"


module Result =
  let ofStringErr r = r |> Result.mapError (fun s -> JsonRpc.Error.InternalError s)

  let lineLookupErr
    (r:
      Result<
        'T,
        {|
          FileName: string<LocalPath>
          Position: FcsPos
        |}
       >)
    =
    r
    |> Result.mapError (fun s -> JsonRpc.Error.InternalError(s |> ErrorMsgUtils.formatLineLookErr))

  let ofCoreResponse (r: CoreResponse<'a>) =
    match r with
    | CoreResponse.Res a -> Ok(Some a)
    | CoreResponse.ErrorRes msg -> Error(JsonRpc.Error.InternalError msg)
    | CoreResponse.InfoRes _ -> Ok None

module AsyncResult =
  let ofCoreResponse (ar: Async<CoreResponse<'a>>) = ar |> Async.map Result.ofCoreResponse
  let ofStringErr (ar: Async<Result<'a, string>>) = ar |> AsyncResult.mapError (fun s -> JsonRpc.Error.InternalError s)


module AcknowledgedNotification =
  let private canceled (ct: CancellationToken) =
    Async.FromContinuations(fun (_, _, cancellation) -> cancellation (OperationCanceledException ct))

  let triggerAndWait
    (notifications: Event<'notification * CancellationToken * TaskCompletionSource<unit> option>)
    (notification: 'notification)
    (ct: CancellationToken)
    =
    async {
      let completion =
        TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

      let gate = obj ()
      let mutable cancellationRequested = false

      use _registration =
        ct.Register(fun () ->
          lock gate (fun () ->
            cancellationRequested <- true
            completion.TrySetCanceled(ct) |> ignore))

      let triggered =
        lock gate (fun () ->
          if cancellationRequested then
            false
          else
            notifications.Trigger(notification, ct, Some completion)
            true)

      if not triggered then
        return! canceled ct
      else
        try
          do! completion.Task |> Async.AwaitTask
        with :? OperationCanceledException ->
          return! canceled ct
    }



type DiagnosticMessage =
  | Add of source: string * Version * diags: Diagnostic[] * completion: TaskCompletionSource<unit> option
  /// Without a version, forgets the source. With one, empties what the source reported up to that version, and tells
  /// the client only when there was something.
  | Clear of source: string * version: Version option * completion: TaskCompletionSource<unit> option
  /// The document was opened again. Its versions start over, so the versions recorded so far reject nothing.
  | Reopened

/// a type that handles bookkeeping for sending file diagnostics.  It will debounce calls and handle sending diagnostics via the configured function when safe
type DiagnosticCollection(sendDiagnostics: DocumentUri -> int option -> Diagnostic[] -> Async<unit>) =
  // Replaced on Dispose. An agent waiting in Receive outlives the cancellation of its token, and must not keep the
  // sender, and the server it captures, alive.
  let mutable sendDiagnostics = sendDiagnostics

  let send uri (diags: Map<string, Version * Diagnostic[]>) =
    let allDiags = Map.toArray diags |> Array.collect (snd >> snd)

    let maxVersion =
      if Map.isEmpty diags then
        None
      else
        Map.toArray diags |> Array.map (snd >> fst) |> Array.max |> Some

    sendDiagnostics uri maxVersion allDiags

  let agents =
    System.Collections.Concurrent.ConcurrentDictionary<
      DocumentUri,
      MailboxProcessor<DiagnosticMessage> * CancellationTokenSource
     >()

  let rec agentFor (uri: DocumentUri) (cts: CancellationTokenSource) =
    let logger = LogProvider.getLoggerByName $"Diagnostics/{uri}"

    let mailbox =
      MailboxProcessor.Start(
        (fun inbox ->
          let rec loop (state: Map<string, Version * Diagnostic[]>) =
            async {
              let! message = inbox.Receive()

              let completion =
                match message with
                | Add(_, _, _, completion)
                | Clear(_, _, completion) -> completion
                | Reopened -> None

              try
                let! newState =
                  async {
                    match message with
                    | Add(source, version, diags, _) ->
                      match Map.tryFind source state with
                      | Some(oldVersion, _) when oldVersion > version -> return state
                      | _ ->
                        let newState = state |> Map.add source (version, diags)
                        do! send uri newState
                        return newState
                    | Clear(source, None, _) ->
                      let newState = state |> Map.remove source
                      do! send uri newState
                      return newState
                    | Clear(source, Some version, _) ->
                      match Map.tryFind source state with
                      | Some(oldVersion, _) when oldVersion > version -> return state
                      | Some(_, diags) when diags.Length > 0 ->
                        let newState = state |> Map.add source (version, [||])
                        do! send uri newState
                        return newState
                      // Nothing is shown for the source: send nothing, and record the version, so that a late
                      // result for an older one is dropped. Reopened resets it for a document opened again.
                      | _ -> return state |> Map.add source (version, [||])
                    | Reopened -> return state |> Map.map (fun _ (_, diags) -> (0, diags))
                  }

                completion |> Option.iter (fun value -> value.TrySetResult() |> ignore)
                return! loop newState
              with ex ->
                replaceAgent uri (inbox, cts)
                completion |> Option.iter (fun value -> value.TrySetException ex |> ignore)

                logger.error (
                  Log.setMessage "Error while sending diagnostics: {message}"
                  >> Log.addExn ex
                  >> Log.addContext "message" ex.Message
                )

                cts.Cancel()
            }

          loop Map.empty),
        cts.Token
      )

    mailbox

  and replaceAgent fileUri failedAgent =
    let replacementCts = new CancellationTokenSource()
    let replacementAgent = agentFor fileUri replacementCts, replacementCts

    if not (agents.TryUpdate(fileUri, replacementAgent, failedAgent)) then
      replacementCts.Cancel()

  let getOrAddAgent fileUri =
    agents.GetOrAdd(
      fileUri,
      fun fileUri ->
        let cts = new CancellationTokenSource()
        let mailbox = agentFor fileUri cts
        (mailbox, cts)
    )

  let removeAgent (fileUri: DocumentUri) =
    match agents.TryRemove(fileUri) with
    | false, _ -> ()
    | true, (_, ctok) -> ctok.Cancel()

  /// If false, no diagnostics will be collected or sent to the client
  member val ClientSupportsDiagnostics = true with get, set

  member x.SetFor(fileUri: DocumentUri, kind: string, version: Version, values: Diagnostic[]) =
    if x.ClientSupportsDiagnostics then
      let mailbox, _ = getOrAddAgent fileUri
      mailbox.Post(Add(kind, version, values, None))

  member x.SetForAndWait(fileUri: DocumentUri, kind: string, version: Version, values: Diagnostic[]) =
    async {
      if x.ClientSupportsDiagnostics then
        let completion =
          TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

        let mailbox, cts = getOrAddAgent fileUri

        use _registration =
          cts.Token.Register(fun () -> completion.TrySetCanceled(cts.Token) |> ignore)

        mailbox.Post(Add(kind, version, values, Some completion))

        try
          do! completion.Task |> Async.AwaitTask
        with :? AggregateException as aggregate when aggregate.InnerExceptions.Count = 1 ->
          return raise aggregate.InnerException
    }

  member x.ClearFor(fileUri: DocumentUri) =
    if x.ClientSupportsDiagnostics then
      removeAgent fileUri
      sendDiagnostics fileUri None [||] |> Async.Start

  member x.ClearFor(fileUri: DocumentUri, kind: string) =
    if x.ClientSupportsDiagnostics then
      let mailbox, _ = getOrAddAgent fileUri
      mailbox.Post(Clear(kind, None, None))

  /// Empties what `kind` reported for the file up to `version`, as SetForAndWait with no diagnostics does, but tells
  /// the client only when `kind` had reported some. For a source that does not run for this version of the file.
  member x.ClearForAndWait(fileUri: DocumentUri, kind: string, version: Version) =
    async {
      if x.ClientSupportsDiagnostics then
        let completion =
          TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)

        let mailbox, cts = getOrAddAgent fileUri

        use _registration =
          cts.Token.Register(fun () -> completion.TrySetCanceled(cts.Token) |> ignore)

        mailbox.Post(Clear(kind, Some version, Some completion))

        try
          do! completion.Task |> Async.AwaitTask
        with :? AggregateException as aggregate when aggregate.InnerExceptions.Count = 1 ->
          return raise aggregate.InnerException
    }

  /// The document was opened again and its versions start over: keeps what is shown, and forgets the versions, so
  /// that they do not reject the reopened document's results.
  member x.ReopenFor(fileUri: DocumentUri) =
    if x.ClientSupportsDiagnostics then
      match agents.TryGetValue fileUri with
      | true, (mailbox, _) -> mailbox.Post Reopened
      | _ -> ()

  interface IDisposable with
    member x.Dispose() =
      sendDiagnostics <- fun _ _ _ -> async.Return()

      for (_, cts) in agents.Values do
        cts.Cancel()

/// The latest analysis batch of each file: the one for its highest version and, for that version, the last started.
/// A batch that a later one for the same or a newer version replaced must publish nothing: with the same version, its
/// result for an earlier configuration would otherwise replace what the later batch reported or cleared. A batch for
/// an older version (a check that finished late) is replaced from its start.
type AnalysisBatches() =
  let batches =
    System.Collections.Concurrent.ConcurrentDictionary<string<LocalPath>, struct (Version * int64)>()

  let counter = ref 0L

  /// Starts a batch for `version` of the file and returns its number.
  member _.Start(file: string<LocalPath>, version: Version) =
    let batch = Interlocked.Increment(&counter.contents)

    // The record of the highest version stays: a batch for an older version, from a check that finished late, must not
    // hide that an earlier batch for the newer version was replaced. Of two batches for one version, the later stays.
    batches.AddOrUpdate(
      file,
      struct (version, batch),
      (fun _ (struct (latestVersion, latest) as recorded) ->
        if version > latestVersion || (version = latestVersion && batch > latest) then
          struct (version, batch)
        else
          recorded)
    )
    |> ignore<struct (Version * int64)>

    batch

  /// Whether a later batch for the same or a newer version of the file replaced `batch`, which analyzes `version`.
  member _.IsSuperseded(file: string<LocalPath>, version: Version, batch: int64) =
    match batches.TryGetValue file with
    | true, struct (latestVersion, latest) -> latest <> batch && latestVersion >= version
    | _ -> false

  /// Runs one batch for `version` of the file: `analyze`, which gets a function that tells whether a later batch
  /// replaced this one, then `notify`. A replaced batch published nothing, so it does not notify: the version is not
  /// analyzed yet, and the batch that replaced it tells the client once its own results are out.
  member this.Run
    (file: string<LocalPath>, version: Version, analyze: (unit -> bool) -> Async<unit>, notify: Async<unit>)
    =
    async {
      let batch = this.Start(file, version)
      let isSuperseded () = this.IsSuperseded(file, version, batch)
      do! analyze isSuperseded

      if not (isSuperseded ()) then
        do! notify
    }

  /// Forgets the file: when its diagnostics are dropped, and when it is opened again and its versions start over.
  member _.Forget(file: string<LocalPath>) = batches.TryRemove file |> ignore<bool * struct (Version * int64)>

  member _.Count = batches.Count

module AnalyzerClears =
  /// Runs the clears one after the other. One that fails is passed to `onFailure` with its name and does not stop the
  /// others.
  let runEach (onFailure: string -> exn -> unit) (clears: (string * Async<unit>) list) =
    async {
      for (name, clear) in clears do
        try
          do! clear
        with e ->
          onFailure name e
    }

module Async =
  open System.Threading.Tasks
  open IcedTasks

  let rec logger = LogProvider.getLoggerByQuotation <@ logger @>

  let inline logCancelled e = logger.trace (Log.setMessage "Operation Cancelled" >> Log.addExn e)

  let withCancellation (ct: CancellationToken) (a: Async<'a>) : Async<'a> =
    asyncEx {
      let! ct2 = Async.CancellationToken
      use cts = CancellationTokenSource.CreateLinkedTokenSource(ct, ct2)

      let tcs =
        new TaskCompletionSource<'a>(TaskCreationOptions.RunContinuationsAsynchronously)

      use _reg = cts.Token.Register(fun () -> tcs.TrySetCanceled(cts.Token) |> ignore)

      let a =
        async {
          try
            let! a = a
            tcs.TrySetResult a |> ignore
          with ex ->
            tcs.TrySetException ex |> ignore
        }

      Async.Start(a, cts.Token)
      return! tcs.Task
    }

  let withCancellationSafe ct work =
    async {
      try
        let! result = withCancellation (ct ()) work
        return Some result
      with
      | :? OperationCanceledException as e ->
        logCancelled e
        return None
      | :? ObjectDisposedException as e when e.Message.Contains("CancellationTokenSource has been disposed") ->
        logCancelled e
        return None
    }

  let StartWithCT ct work = Async.Start(work, ct)

  let startImmediateAsTask ct work = Async.StartImmediateAsTask(work, ct)

[<AutoOpen>]
module ObservableExtensions =
  open System.Reactive.Linq

  type IObservable<'T> with

    /// Fires an event only after the specified interval has passed in which no other pending event has fired. Buffers all events leading up to that emit.
    member x.BufferedDebounce(ts: TimeSpan) =
      x.Publish(fun shared -> shared.Window(shared.Throttle(ts))).SelectMany(fun l -> l.ToList())

module Helpers =
  open Ionide.LanguageServerProtocol.JsonRpc
  let notImplemented<'t> = async.Return LspResult.notImplemented<'t>
  let ignoreNotification = async.Return(())

  let tryGetLineStr pos (text: IFSACSourceText) =
    text.GetLine(pos)
    |> Result.ofOption (fun () ->
      {|
        FileName = text.FileName
        Position = pos
      |})


  let fullPathNormalized = Path.GetFullPath >> Utils.normalizePath >> UMX.untag

  let defaultServerCapabilities =
    { ServerCapabilities.Default with
        HoverProvider = Some(U2.C1 true)
        RenameProvider =
          Some(
            U2.C2
              {
                PrepareProvider = Some true
                WorkDoneProgress = Some false
              }
          )
        DefinitionProvider = Some(U2.C1 true)
        TypeDefinitionProvider = Some(U3.C1 true)
        ImplementationProvider = Some(U3.C1 true)
        ReferencesProvider = Some(U2.C1 true)
        DocumentHighlightProvider = Some(U2.C1 true)
        DocumentSymbolProvider =
          Some(
            U2.C2
              {
                Label = Some "F#"
                WorkDoneProgress = Some false
              }
          )
        WorkspaceSymbolProvider =
          Some(
            U2.C2
              {
                ResolveProvider = Some true
                WorkDoneProgress = Some false
              }
          )
        DocumentFormattingProvider = Some(U2.C1 true)
        DocumentRangeFormattingProvider = Some(U2.C1 true)
        SignatureHelpProvider =
          Some
            {
              TriggerCharacters = Some [| "("; ","; " " |]
              RetriggerCharacters = Some [| ","; ")"; " " |]
              WorkDoneProgress = Some false
            }
        CompletionProvider =
          Some
            {
              ResolveProvider = Some true
              TriggerCharacters = Some([| "."; "'"; "{" |])
              AllCommitCharacters = None //TODO: what chars should commit completions?
              CompletionItem = None
              WorkDoneProgress = Some false
            }
        CodeLensProvider =
          Some
            {
              CodeLensOptions.ResolveProvider = Some true
              WorkDoneProgress = Some false
            }
        CodeActionProvider =
          Some(
            U2.C2
              {
                CodeActionKinds = None
                ResolveProvider = None
                WorkDoneProgress = Some false
              }
          )
        TextDocumentSync =
          Some
          <| U2.C1
            { TextDocumentSyncOptions.Default with
                OpenClose = Some true
                Change = Some TextDocumentSyncKind.Incremental
                Save = Some <| U2.C2 { IncludeText = Some true }
            }
        FoldingRangeProvider = Some(U3.C1 true)
        SelectionRangeProvider = Some(U3.C1 true)
        CallHierarchyProvider = Some(U3.C1 true)
        SemanticTokensProvider =
          Some
          <| U2.C1
            {
              Legend =
                createTokenLegend<ClassificationUtils.SemanticTokenTypes, ClassificationUtils.SemanticTokenModifier>
              Range = Some <| U2.C1 true
              Full = Some(U2.C1 true)
              WorkDoneProgress = Some false
            }
        InlayHintProvider =
          Some
          <| U3.C2
            {
              ResolveProvider = Some false
              WorkDoneProgress = Some false
            }
    }
