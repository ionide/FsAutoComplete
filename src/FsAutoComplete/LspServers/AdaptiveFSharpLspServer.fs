namespace FsAutoComplete.Lsp

open System
open System.Collections.Concurrent
open System.IO
open FsAutoComplete
open FsAutoComplete.Core
open FsAutoComplete.CodeFix
open FsAutoComplete.CodeFix.Types
open FsAutoComplete.Logging
open Ionide.LanguageServerProtocol
open Ionide.LanguageServerProtocol.Server
open Ionide.LanguageServerProtocol.Mappings

open Ionide.LanguageServerProtocol.JsonRpc
open Ionide.LanguageServerProtocol.Types
open Newtonsoft.Json.Linq
open Ionide.ProjInfo.ProjectSystem
open System.Reactive
open System.Runtime.CompilerServices
open System.Runtime.InteropServices
open FsAutoComplete.Adaptive
open FsAutoComplete.LspHelpers

open FSharp.Control.Reactive
open FsToolkit.ErrorHandling
open FsAutoComplete.Telemetry
open FsAutoComplete.Utils.Tracing
open FSharp.UMX

open FSharp.Compiler.Text
open CliWrap
open CliWrap.Buffered
open FSharp.Compiler.EditorServices
open FSharp.Compiler.Symbols
open FSharp.Compiler.Syntax
open Fantomas.Client.Contracts
open Fantomas.Client.LSPFantomasService

open FSharp.Data.Adaptive
open Ionide.ProjInfo
open System.Diagnostics
open IcedTasks
open System.Threading.Tasks
open FsAutoComplete.FCSPatches
open Helpers
open System.Runtime.ExceptionServices
open FSharp.Compiler.CodeAnalysis

module ArrayHelpers =
  let (|EmptyArray|NonEmptyArray|) (a: 'a array) = if a.Length = 0 then EmptyArray else NonEmptyArray a

open ArrayHelpers

module CallHierarchyHelpers =
  /// Determines if a symbol represents a callable (function, method, constructor, or applicable entity)
  let isCallableSymbol (symbol: FSharpSymbol) =
    match symbol with
    | :? FSharpMemberOrFunctionOrValue as mfv ->
      mfv.IsFunction
      || mfv.IsMethod
      || mfv.IsConstructor
      || (mfv.IsProperty
          && not (mfv.LogicalName.Contains("get_") || mfv.LogicalName.Contains("set_")))
    | :? FSharpEntity as ent -> ent.IsClass || ent.IsFSharpRecord || ent.IsFSharpUnion
    | _ -> false

  /// Filters symbol uses to those within a binding range that represent outgoing calls
  let getOutgoingCallsInBinding
    (bindingRange: Range)
    (pos: FSharp.Compiler.Text.Position)
    (allSymbolUses: FSharpSymbolUse seq)
    =
    allSymbolUses
    |> Seq.filter (fun su ->
      Range.rangeContainsRange bindingRange su.Range
      && not su.IsFromDefinition
      && su.Range.Start <> pos
      && isCallableSymbol su.Symbol)
    |> Seq.toArray

  /// Finds the innermost function, member, or module/type level value whose binding contains `pos`,
  /// and returns the range of its binding, its glyph, and the identifiers of its name.
  ///
  /// A local value (`let result = callee ()`) is not a caller, the function around it is.
  let tryFindEnclosingCaller (pos: FSharp.Compiler.Text.Position) (parseTree: ParsedInput) =
    let isInsideExpression (path: SyntaxNode list) =
      path
      |> List.exists (function
        | SyntaxNode.SynExpr _ -> true
        | _ -> false)

    let isMember (SynBinding(valData = SynValData(memberFlags = memberFlags))) = memberFlags.IsSome

    let isFunction (SynBinding(headPat = headPat; expr = expr)) =
      match headPat, expr with
      | SynPat.LongIdent(argPats = SynArgPats.Pats(_ :: _)), _
      | _, (SynExpr.Lambda _ | SynExpr.MatchLambda _) -> true
      | _ -> false

    (pos, parseTree)
    ||> ParsedInput.tryPickLast (fun path node ->
      match node with
      | SyntaxNode.SynBinding(SynBinding(headPat = headPat) as binding) when
        Range.rangeContainsPos binding.RangeOfBindingWithRhs pos
        && (isMember binding || isFunction binding || not (isInsideExpression path))
        ->
        let glyph =
          if isMember binding then
            FSharpGlyph.Method
          else
            FSharpGlyph.Delegate

        match headPat with
        | SynPat.LongIdent(longDotId = longIdentWithDots) ->
          Some(binding.RangeOfBindingWithRhs, glyph, longIdentWithDots.LongIdent)
        | SynPat.Named(ident = SynIdent(ident, _); isThisVal = false) ->
          Some(binding.RangeOfBindingWithRhs, glyph, [ ident ])
        | _ -> None
      | _ -> None)

  /// Gets the appropriate SymbolKind for a given FSharpSymbol
  let getSymbolKind (symbol: FSharpSymbol) =
    match symbol with
    | :? FSharpMemberOrFunctionOrValue as mfv ->
      if mfv.IsConstructor then SymbolKind.Constructor
      elif mfv.IsProperty then SymbolKind.Property
      elif mfv.IsMethod then SymbolKind.Method
      elif mfv.IsEvent then SymbolKind.Event
      else SymbolKind.Function
    | :? FSharpEntity as ent ->
      if ent.IsClass then SymbolKind.Class
      elif ent.IsInterface then SymbolKind.Interface
      elif ent.IsFSharpModule then SymbolKind.Module
      elif ent.IsEnum then SymbolKind.Enum
      elif ent.IsValueType then SymbolKind.Struct
      else SymbolKind.Object
    | _ -> SymbolKind.Function

  /// Extracts the normalized file path segment from a declaration location, handling OS differences
  let private getSourceFileSegment (loc: FSharp.Compiler.Text.Range) : string<NormalizedRepoPathSegment> =
    if Ionide.ProjInfo.ProjectSystem.Environment.isWindows then
      UMX.tag<NormalizedRepoPathSegment> loc.FileName
    else
      UMX.tag<NormalizedRepoPathSegment>(System.IO.Path.GetFileName loc.FileName)

  /// Result of resolving an external symbol's source location
  [<RequireQualifiedAccess>]
  type ExternalSymbolLocationResult =
    /// The file exists locally (either in workspace or already downloaded via SourceLink)
    | LocalFile of filePath: string<LocalPath> * range: FSharp.Compiler.Text.Range
    /// The file was fetched via SourceLink and is now available locally
    | SourceLinkFile of localFilePath: string<LocalPath> * originalRange: FSharp.Compiler.Text.Range
    /// The symbol is external but we couldn't resolve to a local file
    | External of assemblyName: string * range: FSharp.Compiler.Text.Range
    /// No location information available
    | NoLocation

  let private resolveLogger = LogProvider.getLoggerByName "CallHierarchyHelpers"

  /// Tries to resolve a symbol's declaration location to a local file path.
  /// For external symbols (from NuGet packages or FSharp.Core), attempts to fetch the source via SourceLink.
  /// This is a reusable helper that can be used for Call Hierarchy, Go to Definition, etc.
  let tryResolveExternalSymbolLocation (symbol: FSharpSymbol) : Async<ExternalSymbolLocationResult> =
    async {
      match symbol.DeclarationLocation with
      | None -> return ExternalSymbolLocationResult.NoLocation
      | Some declLoc ->
        // Check if the file exists locally
        if System.IO.File.Exists declLoc.FileName then
          return ExternalSymbolLocationResult.LocalFile(Utils.normalizePath declLoc.FileName, declLoc)
        else
          // File doesn't exist locally - try SourceLink
          resolveLogger.info (
            Log.setMessage "Declaration file does not exist locally, attempting SourceLink: {file}"
            >> Log.addContextDestructured "file" declLoc.FileName
          )

          match symbol.Assembly.FileName with
          | None ->
            resolveLogger.warn (
              Log.setMessage "Symbol {symbol} has no assembly file path"
              >> Log.addContextDestructured "symbol" symbol.DisplayName
            )

            return ExternalSymbolLocationResult.External(symbol.Assembly.SimpleName, declLoc)
          | Some assemblyPath ->
            let dllPath = Utils.normalizePath assemblyPath
            let sourceFile = getSourceFileSegment declLoc

            match! Sourcelink.tryFetchSourcelinkFile dllPath sourceFile with
            | Ok localFilePath ->
              resolveLogger.info (
                Log.setMessage "Successfully fetched source via SourceLink: {localPath}"
                >> Log.addContextDestructured "localPath" localFilePath
              )

              return ExternalSymbolLocationResult.SourceLinkFile(localFilePath, declLoc)
            | Error err ->
              resolveLogger.info (
                Log.setMessage "SourceLink fetch failed for {file}: {error}"
                >> Log.addContextDestructured "file" declLoc.FileName
                >> Log.addContextDestructured "error" err
              )

              return ExternalSymbolLocationResult.External(symbol.Assembly.SimpleName, declLoc)
    }

open CallHierarchyHelpers
open FantomasReporting

type AdaptiveFSharpLspServer
  (
    workspaceLoader: IWorkspaceLoader,
    lspClient: FSharpLspClient,
    sourceTextFactory: ISourceTextFactory,
    useTransparentCompiler: bool
  ) =

  let mutable lastFSharpDocumentationTypeCheck: ParseAndCheckResults option = None

  let logger = LogProvider.getLoggerFor<AdaptiveFSharpLspServer>()


  let fantomasLogger = LogProvider.getLoggerByName "Fantomas"

  let fantomasService: FantomasService =
    new LSPFantomasService(fun level message -> logMessage fantomasLogger level message) :> FantomasService

  /// What was last reported for a file, keyed by its path. The daemon raises a configuration
  /// warning for every format request rather than only when something changed, so without this the
  /// same message would be shown again on every format.
  let reportedConfigurationProblems = ConcurrentDictionary<string, string>()

  /// Whether the client can be asked to open a file, so the warning can offer to. A client that
  /// cannot gets the same message without the actions rather than actions that do nothing.
  let clientSupportsShowDocument () =
    match lspClient.ClientCapabilities with
    | Some {
             Window = Some { ShowDocument = Some showDocument }
           } -> showDocument.Support
    | _ -> false

  let handleConfigurationWarning (warning: ConfigurationWarning) =
    let summary =
      warning.Problems |> Array.map describeConfigurationProblem |> String.concat "; "

    if String.IsNullOrEmpty summary then
      // An empty warning means nothing is wrong any more, which clears what was reported earlier.
      reportedConfigurationProblems.TryRemove(warning.FilePath) |> ignore
    else
      let isNew =
        match reportedConfigurationProblems.TryGetValue warning.FilePath with
        | true, previous -> previous <> summary
        | _ -> true

      if isNew then
        reportedConfigurationProblems[warning.FilePath] <- summary

        async {
          try
            // Which Fantomas is running is the other half of "that is not a setting Fantomas has":
            // an older Fantomas than the setting is more often the cause than a typo.
            let fantomas = describeFantomas warning

            fantomasLogger.warn (
              Log.setMessage
                "{fantomas} could not act on the configuration for {file} from {editorConfigFiles}: {problems}"
              >> Log.addContext "fantomas" fantomas
              >> Log.addContext "file" warning.FilePath
              >> Log.addContextDestructured "editorConfigFiles" warning.EditorConfigFiles
              >> Log.addContext "problems" summary
            )

            let message =
              sprintf
                "%s ignored part of the configuration for \"%s\": %s."
                fantomas
                (Path.GetFileName warning.FilePath)
                summary

            let documents = documentsToOpen warning

            if not (clientSupportsShowDocument ()) then
              do!
                lspClient.WindowShowMessage
                  {
                    Type = MessageType.Warning
                    Message = message
                  }
            else
              let! response =
                lspClient.WindowShowMessageRequest
                  {
                    Type = MessageType.Warning
                    Message = message
                    Actions =
                      documents
                      |> List.map (fun (title, _) -> { Title = title })
                      |> Array.ofList
                      |> Some
                  }

              match response with
              | Ok(Some action) ->
                match documents |> List.tryFind (fun (title, _) -> title = action.Title) with
                | Some(_, path) ->
                  let! _ =
                    lspClient.WindowShowDocument
                      {
                        Uri = Path.FilePathToUri path
                        External = None
                        TakeFocus = Some true
                        Selection = None
                      }

                  ()
                | None -> ()
              | _ -> ()
          with e ->
            fantomasLogger.warn (
              Log.setMessage "Could not report the Fantomas configuration warning for {file}"
              >> Log.addContext "file" warning.FilePath
              >> Log.addExn e
            )
        }
        |> Async.Start

  let thisType = typeof<AdaptiveFSharpLspServer>

  let disposables = new Disposables.CompositeDisposable()

  do
    disposables.Add(
      fantomasService.ConfigurationWarnings
      |> Observable.subscribe handleConfigurationWarning
    )

    // Disposing the service kills the daemons it started. Without this every `fantomas daemon`
    // process FSAC launched outlives the session that launched it.
    disposables.Add(fantomasService)

  let state =
    new AdaptiveState(lspClient, sourceTextFactory, workspaceLoader, useTransparentCompiler)

  do disposables.Add(state)

  [<return: Struct>]
  let rec (|Cancelled|_|) (e: exn) =
    match e with
    | :? TaskCanceledException -> ValueSome(e)
    | :? OperationCanceledException -> ValueSome(e)
    | :? System.AggregateException as aex ->
      if aex.InnerExceptions.Count = 1 then
        (|Cancelled|_|) aex.InnerException
      else
        ValueNone
    | _ -> ValueNone

  let logException e cfg =
    match e with
    | Cancelled e -> logger.info (cfg >> Log.addExn e)
    | e -> logger.error (cfg >> Log.addExn e)

  let returnException e logCfg =
    logException e logCfg

    match e with
    | Cancelled _ -> LspResult.requestCancelled
    | e -> LspResult.internalError (string e)


  let getFilePathAndPosition (p: ITextDocumentPositionParams) =
    let filePath = p.GetFilePath() |> Utils.normalizePath
    let pos = p.GetFcsPos()
    filePath, pos

  member private x.handleSemanticTokens (filePath: string<LocalPath>) range : AsyncLspResult<SemanticTokens option> =
    asyncResult {

      let! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr
      let r = tyRes.GetCheckResults.GetSemanticClassification(range)
      let filteredRanges = Commands.scrubRanges r

      // FCS reports symbol kinds but does not distinguish declarations and definitions from references.
      // It also classifies function parameters as LocalValue, the same as ordinary let bindings.
      // Collect the syntax-derived sites in one parse-tree walk to supplement the FCS classifications.
      // See https://github.com/ionide/FsAutoComplete/issues/1359 for the parameter case.
      let semanticTokenSites =
        FsacSemanticTokenSites.collectRanges tyRes.GetParseResults.ParseTree

      let parameterRanges =
        semanticTokenSites.Parameters
        |> System.Collections.Generic.HashSet<FSharp.Compiler.Text.Range>

      let definitionRanges =
        semanticTokenSites.Definitions
        |> System.Collections.Generic.HashSet<FSharp.Compiler.Text.Range>

      let declarationRanges =
        semanticTokenSites.Declarations
        |> System.Collections.Generic.HashSet<FSharp.Compiler.Text.Range>

      let isDeclarableTokenType =
        function
        | ClassificationUtils.SemanticTokenTypes.Function
        | ClassificationUtils.SemanticTokenTypes.Method
        | ClassificationUtils.SemanticTokenTypes.Type
        | ClassificationUtils.SemanticTokenTypes.Class
        | ClassificationUtils.SemanticTokenTypes.Struct
        | ClassificationUtils.SemanticTokenTypes.Interface
        | ClassificationUtils.SemanticTokenTypes.Enum -> true
        | _ -> false

      let lspTypedRanges =
        filteredRanges
        |> Array.map (fun item ->
          let ty, mods = ClassificationUtils.map item.Type

          let ty, mods =
            match item.Type with
            | SemanticClassificationType.LocalValue when parameterRanges.Contains(item.Range) ->
              ClassificationUtils.SemanticTokenTypes.Parameter, []
            | _ -> ty, mods

          let mods =
            if isDeclarableTokenType ty && definitionRanges.Contains(item.Range) then
              ClassificationUtils.SemanticTokenModifier.Definition :: mods
            elif isDeclarableTokenType ty && declarationRanges.Contains(item.Range) then
              ClassificationUtils.SemanticTokenModifier.Declaration :: mods
            else
              mods

          struct (fcsRangeToLsp item.Range, ty, mods))

      // FCS does not emit semantic tokens for the `null` keyword in nullable type
      // annotations like `string | null`. Supplement the FCS tokens by scanning the
      // parse tree for `SynType.WithNull` nodes and emitting a `Keyword` token for
      // each `null` keyword found. See https://github.com/ionide/FsAutoComplete/issues/1381
      let nullKeywordTokens =
        NullableTypes.collectNullKeywordRanges tyRes.GetParseResults.ParseTree
        |> Seq.choose (fun nullFcsRange ->
          let inRange =
            match range with
            | None -> true
            | Some r -> Range.rangeContainsRange r nullFcsRange

          if inRange then
            Some(struct (fcsRangeToLsp nullFcsRange, ClassificationUtils.SemanticTokenTypes.Keyword, []))
          else
            None)
        |> Array.ofSeq

      let allTypedRanges = Array.append lspTypedRanges nullKeywordTokens

      match encodeSemanticHighlightRanges allTypedRanges with
      | None -> return None
      | Some encoded -> return (Some { Data = encoded; ResultId = None }) // TODO: provide a resultId when we support delta ranges
    }

  member __.HandleFormatting
    (
      fileName: string<LocalPath>,
      action: unit -> Async<Result<FormatDocumentResponse, string>>,
      handlerFormattedDoc: (IFSACSourceText * string) -> TextEdit[],
      handleFormattedRange: (IFSACSourceText * string * FormatSelectionRange) -> TextEdit[]
    ) : Async<LspResult<option<_>>> =
    asyncResult {
      let tags = [ SemanticConventions.fsac_sourceCodePath, box fileName ]
      use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

      try


        let! res = action () |> AsyncResult.ofStringErr

        let rootPath = state.RootPath

        match res with
        | (FormatDocumentResponse.Formatted(sourceText, formatted)) ->
          let result = handlerFormattedDoc (sourceText, formatted)

          return (Some(result))
        | (FormatDocumentResponse.FormattedRange(sourceText, formatted, range)) ->
          let result = handleFormattedRange (sourceText, formatted, range)

          return (Some(result))
        | FormatDocumentResponse.Ignored ->
          let fileName = UMX.untag fileName |> Path.GetFileName

          do!
            lspClient.WindowShowMessage
              {
                Type = MessageType.Info
                Message = (sprintf "\"%s\" is ignored by a .fantomasignore file." fileName)
              }

          return None
        | FormatDocumentResponse.UnChanged -> return None
        // Nothing to apply, and nothing to report: the client asked for this to stop.
        | FormatDocumentResponse.Cancelled -> return None
        | FormatDocumentResponse.ToolNotPresent ->
          let actions =
            [|
              if Option.isSome rootPath then
                { Title = "Install locally" }
                { Title = "Install globally" }
            |]

          let! response =
            lspClient.WindowShowMessageRequest
              {
                Type = MessageType.Warning
                Message = "No Fantomas install was found."
                Actions = Some actions
              }

          match response with
          | (Some { Title = "Install locally" }) ->
            do!
              rootPath
              |> Option.map (fun rootPath ->
                asyncEx {
                  let dotConfig = Path.Combine(rootPath, ".config", "dotnet-tools.json")

                  if not (File.Exists dotConfig) then
                    let! result =
                      Cli
                        .Wrap("dotnet")
                        .WithArguments("new tool-manifest")
                        .WithWorkingDirectory(rootPath)
                        .ExecuteBufferedAsync()
                        .Task

                    if result.ExitCode <> 0 then
                      fantomasLogger.warn (
                        Log.setMessage (sprintf "Unable to create a new tool manifest in %s" rootPath)
                      )
                  else
                    let dotConfigContent = File.ReadAllText dotConfig

                    if dotConfigContent.Contains("fantomas") then
                      // uninstall a older, non-compatible version of fantomas
                      let! result =
                        Cli
                          .Wrap("dotnet")
                          .WithArguments("tool uninstall fantomas")
                          .WithWorkingDirectory(rootPath)
                          .ExecuteBufferedAsync()
                          .Task

                      if result.ExitCode <> 0 then
                        fantomasLogger.warn (
                          Log.setMessage (
                            sprintf "Unable to uninstall a non compatible version of fantomas in %s" rootPath
                          )
                        )

                  let! result =
                    Cli
                      .Wrap("dotnet")
                      .WithArguments("tool install fantomas")
                      .WithWorkingDirectory(rootPath)
                      .ExecuteBufferedAsync()
                      .Task

                  if result.ExitCode = 0 then
                    fantomasLogger.info (Log.setMessage (sprintf "fantomas was installed locally at %A" rootPath))

                    do!
                      lspClient.WindowShowMessage
                        {
                          Type = MessageType.Info
                          Message = "fantomas was installed locally."
                        }

                    fantomasService.ClearCache()
                  else
                    fantomasLogger.warn (
                      Log.setMessage (sprintf "Unable to install a compatible version of fantomas in %s" rootPath)
                    )
                }

              )
              |> Option.defaultValue (async { return () })
          | (Some { Title = "Install globally" }) ->
            let! result =
              Cli.Wrap("dotnet").WithArguments("tool install -g fantomas").ExecuteBufferedAsync().Task

            if result.ExitCode = 0 then
              fantomasLogger.info (Log.setMessage "fantomas was installed globally")

              do!
                lspClient.WindowShowMessage
                  {
                    Type = MessageType.Info
                    Message = "fantomas was installed globally."
                  }

              fantomasService.ClearCache()
            else
              fantomasLogger.warn (Log.setMessage "Unable to install a compatible version of fantomas globally")
          | _ -> ()

          return! LspResult.internalError "Fantomas install not found."
        | (FormatDocumentResponse.Error ex) -> return! LspResult.internalError ex
      with e ->
        trace |> Tracing.recordException e
        let logCfg = Log.setMessage "HandleFormatting Request Errored"
        return! returnException e logCfg
    }

  member __.ScriptFileProjectOptions = state.ScriptFileProjectOptions.Publish

  member private x.logUnimplementedRequest<'t, 'u>
    (argValue: 't, [<CallerMemberName; Optional; DefaultParameterValue("")>] caller: string)
    =
    logger.info (
      Log.setMessage $"{caller} request: {{params}}"
      >> Log.addContextDestructured "params" argValue
    )

    Helpers.notImplemented<'u>

  member private x.logIgnoredNotification<'t>
    (argValue: 't, [<CallerMemberName; Optional; DefaultParameterValue("")>] caller: string)
    =
    logger.info (
      Log.setMessage $"{caller} request: {{params}}"
      >> Log.addContextDestructured "params" argValue
    )

    Helpers.ignoreNotification

  ///<summary>
  /// Transform a config DTO to use (old FSIExtraParameters) xor (new FSIExtraInteractiveParameters and FSIExtraSharedParameters).
  ///</summary>
  ///<remarks>
  /// We expect to eventually deprecate FSIExtraParameters in favor of the two
  /// new, specialized versions. For now, mimic old behavior either silently
  /// or loudly, depending on the client's combination of config options. This
  /// method and the consumption of it can be removed after deprecation.
  ///</remarks>
  static member private oldOrNewExtraParams(dto: FSharpConfigDto) =
    match dto.FSIExtraParameters, dto.FSIExtraInteractiveParameters, dto.FSIExtraSharedParameters with
    // old-style, silent success; start warning when we plan to
    // deprecate
    | Some(NonEmptyArray p), (None | Some EmptyArray), (None | Some EmptyArray) ->
      let c =
        { dto with
            FSIExtraSharedParameters = Some p
        }

      None, c
    // mix old and new, warn and mimic old behavior
    | Some(NonEmptyArray p), Some(NonEmptyArray _), _
    | Some(NonEmptyArray p), _, Some(NonEmptyArray _) ->
      let m: ShowMessageParams =
        {
          Type = MessageType.Warning
          Message =
            "Do not mix usage of FSIExtraParameters and (FSIExtraInteractiveParameters or FSIExtraSharedParameters)."
        }

      let c =
        { dto with
            FSIExtraSharedParameters = Some p
        }

      Some m, c
    // no old parameter, proceed happily
    | Some EmptyArray, _, _ -> None, dto
    | None, _, _ -> None, dto

  interface IFSharpLspServer with
    override x.Shutdown() = asyncResult { return (x :> System.IDisposable).Dispose() }

    override _.Initialize(p: InitializeParams) =
      asyncResult {
        let tags = [ "InitializeParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (Log.setMessage "Initialize Request {p}" >> Log.addContextDestructured "p" p)

          let configMessage =
            p.InitializationOptions
            |> Option.bind (fun options -> if options.HasValues then Some options else None)
            |> Option.map Server.deserialize<FSharpConfigDto>
            |> Option.map AdaptiveFSharpLspServer.oldOrNewExtraParams

          match Option.bind fst configMessage with
          | Some message -> do! lspClient.WindowShowMessage message
          | None -> ()

          let c =
            configMessage
            |> Option.map snd
            |> Option.map FSharpConfig.FromDto
            |> Option.defaultValue FSharpConfig.Default

          logger.info (
            Log.setMessage "Initialization options {items}"
            >> Log.addContextDestructured "items" c
          )

          let inlineValueToggle: InlineValueOptions option =
            match c.InlineValues.Enabled with
            | Some true -> Some { WorkDoneProgress = None }
            | Some false -> None
            | None -> None

          let actualRootPath =
            match p.RootUri with
            | Some rootUri -> Some(Path.FileUriToLocalPath rootUri)
            | None -> p.RootPath

          let projs =
            match actualRootPath, c.AutomaticWorkspaceInit with
            | None, _
            | _, false -> state.WorkspacePaths
            | Some rootPath, true ->
              let peeks =
                WorkspacePeek.peek rootPath c.WorkspaceModePeekDeepLevel (c.ExcludeProjectDirectories |> List.ofArray)
                |> List.map Workspace.mapInteresting
                |> List.sortByDescending (fun x ->
                  match x with
                  | CommandResponse.WorkspacePeekFound.Solution sln -> Workspace.countProjectsInSln sln
                  | CommandResponse.WorkspacePeekFound.Directory _ -> -1)

              logger.info (
                Log.setMessage "Choosing from interesting items {items}"
                >> Log.addContextDestructured "items" peeks
              )

              match peeks with
              | [] -> []
              | [ CommandResponse.WorkspacePeekFound.Directory projs ] -> projs.Fsprojs
              | CommandResponse.WorkspacePeekFound.Solution sln :: _ ->
                sln.Items |> List.collect Workspace.foldFsproj |> List.map fst
              | _ -> []
              |> List.map (Utils.normalizePath)
              |> HashSet.ofList
              |> WorkspaceChosen.Projs

          transact (fun () ->
            state.RootPath <- actualRootPath
            state.ClientCapabilities <- Some p.Capabilities
            lspClient.ClientCapabilities <- Some p.Capabilities

            state.DiagnosticCollections.ClientSupportsDiagnostics <-
              match p.Capabilities with
              | {
                  TextDocument = Some { PublishDiagnostics = Some _ }
                } -> true
              | _ -> false

            state.Config <- c
            state.WorkspacePaths <- projs)

          let defaultSettings =
            { Helpers.defaultServerCapabilities with
                TextDocumentSync =
                  Helpers.defaultServerCapabilities.TextDocumentSync
                  |> Option.map (fun x ->
                    match x with
                    | U2.C1 x ->
                      U2.C1
                        { x with
                            Change = Some TextDocumentSyncKind.Incremental
                        }
                    | x -> x)
                InlineValueProvider = inlineValueToggle |> Option.map U3.C2
            }

          let response: Ionide.LanguageServerProtocol.Types.InitializeResult =
            {
              Capabilities = defaultSettings
              ServerInfo =
                Some
                  {
                    InitializeResultServerInfo.Name = "FsAutoComplete"
                    Version = Some <| FsAutoComplete.Utils.Version.info().Version
                  }
            }

          return response

        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "Initialize Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.Initialized(_) =
      async {
        use trace = fsacActivitySource.StartActivityForType(thisType)

        try
          logger.info (Log.setMessage "Initialized request")
          let! _ = state.ParseAllFiles()
          return ()
        with e ->

          trace |> Tracing.recordException e

          logException e (Log.setMessage "Initialized Request Errored")

          return ()
      }

    override __.TextDocumentDidOpen(p: DidOpenTextDocumentParams) =
      async {
        let tags = [ "DidOpenTextDocumentParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentDidOpen Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let doc = p.TextDocument
          let filePath = doc.GetFilePath() |> Utils.normalizePath

          do! state.OpenDocument(filePath, doc.Text, doc.Version)

        with e ->
          trace |> Tracing.recordException e

          logException
            e
            (Log.setMessage "TextDocumentDidOpen Request Errored {p}"
             >> Log.addContextDestructured "p" p)

          return ()
      }

    override __.TextDocumentDidClose(p: DidCloseTextDocumentParams) =
      async {
        let tags = [ "DidCloseTextDocumentParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentDidClose Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let doc = p.TextDocument
          do! state.ForgetDocument doc.Uri
          return ()

        with e ->
          trace |> Tracing.recordException e

          logException
            e
            (Log.setMessage "TextDocumentDidClose Request Errored {p}"
             >> Log.addContextDestructured "p" p)

          return ()
      }

    override __.TextDocumentDidChange(p: DidChangeTextDocumentParams) =
      async {
        let tags = [ "DidChangeTextDocumentParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentDidChange Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let doc = p.TextDocument
          let filePath = doc.GetFilePath() |> Utils.normalizePath
          do! state.ChangeDocument(filePath, p)

          return ()
        with e ->
          trace |> Tracing.recordException e

          logException
            e
            (Log.setMessage "TextDocumentDidChange Request Errored {p}"
             >> Log.addContextDestructured "p" p)

          return ()
      }

    override __.TextDocumentDidSave(p: DidSaveTextDocumentParams) =
      async {
        let tags = [ "DidSaveTextDocumentParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try

          logger.info (
            Log.setMessage "TextDocumentDidSave Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let doc = p.TextDocument
          let filePath = doc.GetFilePath() |> Utils.normalizePath

          do! state.SaveDocument(filePath, p.Text)

          do! lspClient.CodeLensRefresh()

          logger.info (
            Log.setMessage "TextDocumentDidSave Request Finished: {params}"
            >> Log.addContextDestructured "params" p
          )

          return ()
        with e ->
          trace |> Tracing.recordException e

          logException
            e
            (Log.setMessage "TextDocumentDidSave Request Errored {p}"
             >> Log.addContextDestructured "p" p)

        return ()
      }

    override __.TextDocumentCompletion(p: CompletionParams) =
      asyncResult {
        let tags = [ "CompletionParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentCompletion Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let (filePath, pos) = getFilePathAndPosition p

          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr

          if volatileFile.Source.Length = 0 then
            return None // An empty file has empty completions. Otherwise we would error down there
          else

            let! lineStr = volatileFile.Source |> tryGetLineStr pos |> Result.lineLookupErr

            if lineStr.TrimStart().StartsWith("#", StringComparison.Ordinal) then
              let completionList =
                {
                  IsIncomplete = false
                  Items = KeywordList.hashSymbolCompletionItems
                  ItemDefaults = None
                }


              return! LspResult.success (Some(U2.C2 completionList))
            else
              let config = state.Config

              let rec retryAsyncOption (delay: TimeSpan) timesLeft handleError action =
                async {
                  match! action with
                  | Ok x -> return Ok x
                  | Error e when timesLeft >= 0 ->
                    let nextAction = handleError e
                    do! Async.Sleep(delay)
                    return! retryAsyncOption delay (timesLeft - 1) handleError nextAction
                  | Error e -> return Error e
                }

              let getCompletions forceGetTypeCheckResultsStale rereadFile =
                asyncResult {

                  let! volatileFile =
                    if rereadFile then
                      state.GetOpenFileOrRead filePath
                    else
                      async { return Ok volatileFile }

                  let! lineStr =
                    volatileFile.Source
                    |> tryGetLineStr pos
                    |> Result.mapError ErrorMsgUtils.formatLineLookErr
                  //TODO ⮝⮝⮝ good candidate for better error model -- review!

                  // TextDocumentCompletion will sometimes come in before TextDocumentDidChange
                  // This will require the trigger character to be at the place VSCode says it is
                  // Otherwise we'll fail here and our retry logic will come into place
                  do!
                    match p.Context with
                    | Some({
                             TriggerKind = CompletionTriggerKind.TriggerCharacter
                           } as context) ->
                      volatileFile.Source.TryGetChar pos |> Option.map string = context.TriggerCharacter
                    | _ -> true
                    |> Result.requireTrue $"TextDocumentCompletion was sent before TextDocumentDidChange"

                  // Special characters like parentheses, brackets, etc. require a full type check
                  let isSpecialChar = Option.exists (Char.IsLetterOrDigit >> not)

                  let previousCharacter = volatileFile.Source.TryGetChar(FcsPos.subtractColumn pos 1)

                  let! typeCheckResults =
                    if isSpecialChar previousCharacter then
                      state.GetOpenFileTypeCheckResults filePath
                    else
                      forceGetTypeCheckResultsStale filePath

                  let getAllSymbols () =
                    if config.ExternalAutocomplete then
                      typeCheckResults.GetAllEntities true
                    else
                      []

                  let! (decls, residue, shouldKeywords) =
                    Debug.measure "TextDocumentCompletion.TryGetCompletions" (fun () ->
                      typeCheckResults.TryGetCompletions pos lineStr getAllSymbols
                      |> AsyncResult.ofOption (fun () -> "No TryGetCompletions results"))

                  do! Result.requireNotEmpty "Should not have empty completions" decls

                  return Some(decls, residue, shouldKeywords, typeCheckResults, getAllSymbols, volatileFile)
                }

              let handleError e =
                match e with
                | "Should not have empty completions" ->
                  // If we don't get any completions, assume we need to wait for a full typecheck
                  // No need to re-read the file — only the typecheck results matter
                  getCompletions state.GetOpenFileTypeCheckResults false
                | "TextDocumentCompletion was sent before TextDocumentDidChange" ->
                  // File content is stale, re-read on next attempt
                  getCompletions state.GetOpenFileTypeCheckResultsCached true
                | _ -> getCompletions state.GetOpenFileTypeCheckResultsCached true

              let getCodeToInsert (d: DeclarationListItem) =
                match d.NamespaceToOpen with
                | Some no when config.FullNameExternalAutocomplete -> sprintf "%s.%s" no d.NameInCode
                | _ -> d.NameInCode

              let createCompletionItem (config: FSharpConfig) (id: int) (d: DeclarationListItem) =
                let code = getCodeToInsert d

                /// The `label` for completion "System.Math.Ceiling" will be displayed as "Ceiling (System.Math)". This is to bias the viewer towards the member name,
                /// with the namespace being less-important. The `filterText` is the text that will be used to filter the list of completions as the user types.
                /// Prepending the member name to the filter text makes it so that the text the user is mot likely typing catches more relevant members at the head of the list.
                /// e.f. "CeilingSystem.Math.Ceiling" means that the user typing `ceiling` will catch all of the members named ceiling that are in the available namespaces
                let label, filterText =
                  match d.NamespaceToOpen with
                  | Some no when config.FullNameExternalAutocomplete ->
                    sprintf "%s (%s)" d.NameInList no, d.NameInList + code
                  | Some no -> sprintf "%s (open %s)" d.NameInList no, d.NameInList
                  | None -> d.NameInList, d.NameInList

                { CompletionItem.Create(d.NameInList) with
                    Data = Some(JValue(d.FullName))
                    Kind = (state.GlyphToCompletionKind) d.Glyph
                    InsertText = Some code
                    SortText = Some(sprintf "%06d" id)
                    FilterText = Some filterText
                    Label = label
                }

              match!
                retryAsyncOption
                  (TimeSpan.FromMilliseconds(15.))
                  100
                  handleError
                  (getCompletions state.GetOpenFileTypeCheckResultsCached false)
                |> AsyncResult.ofStringErr
              with
              | None -> return! LspResult.success (None)
              | Some(decls, _, shouldKeywords, typeCheckResults, _, volatileFile) ->

                return!
                  Debug.measure "TextDocumentCompletion.TryGetCompletions success"
                  <| fun () ->
                    [
                      for d in decls do
                        d.FullName, (d, pos, filePath, volatileFile.Source.GetLine, typeCheckResults.GetAST)
                    ]

                    |> state.UpdateAutocompleteItems
                    |> ignore<bool>

                    let includeKeywords = config.KeywordsAutocomplete && shouldKeywords

                    let items = decls |> Array.mapi (createCompletionItem config)

                    let its =
                      if not includeKeywords then
                        items
                      else
                        Array.append items KeywordList.keywordCompletionItems

                    let completionList =
                      {
                        IsIncomplete = false
                        Items = its
                        ItemDefaults = None
                      }

                    LspResult.success (Some(U2.C2 completionList))

        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentCompletion Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.CompletionItemResolve(ci: CompletionItem) =
      let config = state.Config

      let mapHelpText (ci: CompletionItem) (text: HelpText) =
        match text with
        | HelpText.Simple(symbolName, text) ->
          let d: U2<_, MarkupContent> =
            U2.C2(
              {
                Kind = MarkupKind.Markdown
                Value = text
              }
            )

          { ci with
              Detail = Some symbolName
              Documentation = Some d
          }
        | HelpText.Full(_name, tip, additionalEdit) ->
          let (si, comment) = TipFormatter.formatCompletionItemTip tip

          let edits, label =
            match additionalEdit with
            | None -> None, ci.Label
            | Some { Namespace = ns; Position = fcsPos } ->
              let text =
                let indentation = String(' ', fcsPos.Column)
                $"{indentation}open {ns}\n"

              let insertPos =
                { (fcsPos |> fcsPosToLsp) with
                    Character = 0u
                }

              let displayText =
                match config.ExternalAutocomplete, ci.Label.Split(" (open ") with
                | true, [| label; _ |] -> label
                | true, [| label |] -> label
                | _, _ -> ci.Label

              Some
                [|
                  {
                    TextEdit.NewText = text
                    TextEdit.Range = { Start = insertPos; End = insertPos }
                  }
                |],
              $"{displayText} (open {ns})"

          let d =
            U2.C2(
              {
                Kind = MarkupKind.Markdown
                Value = comment
              }
            )

          { ci with
              Detail = Some si
              Documentation = Some d
              AdditionalTextEdits = edits
              Label = label
          }

      let helpText sym =
        match KeywordList.keywordDescriptions.TryGetValue sym with
        | true, s -> CoreResponse.Res(HelpText.Simple(sym, s))
        | _ ->
          match KeywordList.hashDirectives.TryGetValue sym with
          | true, s -> CoreResponse.Res(HelpText.Simple(sym, s))
          | _ ->
            let sym =
              if
                sym.StartsWith("``", StringComparison.Ordinal)
                && sym.EndsWith("``", StringComparison.Ordinal)
              then
                sym.TrimStart([| '`' |]).TrimEnd([| '`' |])
              else
                sym

            match state.GetAutoCompleteByDeclName sym with
            | None -> //Isn't in sync filled cache, we don't have result
              CoreResponse.ErrorRes(sprintf "No help text available for symbol '%s'" sym)
            | Some(decl, _pos, _fn, _, _) -> //Is in sync filled cache, try to get results from async filled caches or calculate if it's not there

              let tip = decl.Description

              let n =
                match state.GetAutoCompleteNamespacesByDeclName sym with
                | Some s when not config.FullNameExternalAutocomplete -> Some s
                | _ -> None

              CoreResponse.Res(HelpText.Full(sym, tip, n))


      asyncResult {
        let tags = [ "CompletionItem", box ci ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "CompletionItemResolve Request: {params}"
            >> Log.addContextDestructured "params" ci
          )

          return!
            match ci.Data with
            | None -> LspResult.internalError "No FullName"
            | Some fullName ->
              helpText (fullName.ToString())
              |> Result.ofCoreResponse
              |> Result.bimap
                (function
                | None -> ci
                | Some text -> mapHelpText ci text)
                (fun _ -> ci)
              |> LspResult.success

        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "CompletionItemResolve Request Errored {p}"
            >> Log.addContextDestructured "p" ci

          return! returnException e logCfg
      }

    override x.TextDocumentSignatureHelp(p: SignatureHelpParams) =
      asyncResult {
        let tags = [ "SignatureHelpParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentSignatureHelp Request: {params}"
            >> Log.addContextDestructured "params" p
          )


          let (filePath, pos) = getFilePathAndPosition p
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr
          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr



          let charAtCaret =
            p.Context |> Option.bind (fun c -> c.TriggerCharacter) |> Option.map char

          match!
            SignatureHelp.getSignatureHelpFor (tyRes, pos, volatileFile.Source, charAtCaret, None)
            |> AsyncResult.ofStringErr
          with
          | None ->
            ()
            return! LspResult.success None
          | Some sigHelp ->
            // sigHelpKind <- Some sigHelp.SigHelpKind

            let sigs =
              sigHelp.Methods
              |> Array.map (fun m ->
                let (signature, comment) = TipFormatter.formatPlainTip m.Description

                let parameters =
                  match sigHelp.FunctionApplicationParameters with
                  | Some extraParams ->
                    // For curried function application, GetMethods only returns the first curried
                    // group; use the full curried parameter list so editors can highlight the
                    // correct parameter for every argument position (fixes #744).
                    extraParams
                    |> Array.map (fun (name, typeDisplay) ->
                      {
                        ParameterInformation.Label = U2.C1 name
                        Documentation = if typeDisplay = "" then None else Some(U2.C1 typeDisplay)
                      })
                  | None ->
                    m.Parameters
                    |> Array.map (fun p ->
                      {
                        ParameterInformation.Label = U2.C1 p.ParameterName
                        Documentation = Some(U2.C1(TipFormatter.cleanParameterDisplay p.Display.Parts))
                      })

                let d =
                  U2.C2(
                    {
                      Kind = MarkupKind.Markdown
                      Value = comment
                    }
                  )

                {
                  SignatureInformation.Label = signature
                  Documentation = Some d
                  Parameters = Some parameters
                  ActiveParameter = None
                })

            let res =
              {
                Signatures = sigs
                ActiveSignature = sigHelp.ActiveOverload
                ActiveParameter = sigHelp.ActiveParameter
              }

            return! LspResult.success (Some res)
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentSignatureHelp Request: {params}"
            >> Log.addContextDestructured "params" p

          return! returnException e logCfg
      }

    override x.TextDocumentHover(p: HoverParams) =
      asyncResult {
        let tags = [ "HoverParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentHover Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let (filePath, pos) = getFilePathAndPosition p
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr
          let! lineStr = volatileFile.Source |> tryGetLineStr pos |> Result.lineLookupErr
          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

          match tyRes.TryGetToolTipEnhanced pos lineStr with
          | Some tooltipResult ->
            logger.info (
              Log.setMessage "TryGetToolTipEnhanced : {params}"
              >> Log.addContextDestructured "params" tooltipResult
            )

            let formatCommentStyle =
              let config = state.Config

              if config.TooltipMode = "full" then
                TipFormatter.FormatCommentStyle.FullEnhanced
              else if config.TooltipMode = "summary" then
                TipFormatter.FormatCommentStyle.SummaryOnly
              else
                TipFormatter.FormatCommentStyle.Legacy

            let showExternalDocumentation = state.Config.TooltipShowDocumentationLink
            let tryResolveCref = tyRes.GetCrefResolver()

            let linkContext: CommandResponse.DocumentationLinkContext option =
              Some
                {
                  FileName = filePath |> UMX.untag
                  Line = int p.Position.Line
                  Character = int p.Position.Character
                }

            match
              TipFormatter.tryFormatTipEnhanced
                tooltipResult.ToolTipText
                formatCommentStyle
                showExternalDocumentation
                tryResolveCref
            with
            | TipFormatter.TipFormatterResult.Success tooltipInfo ->
              let formattedDocComment =
                tooltipInfo.DocComment
                |> CommandResponse.addDocumentationLinkContext linkContext

              let response =
                {
                  Contents =
                    U3.C3
                      [|
                        // Display the signature as a code block
                        tooltipResult.Signature
                        |> TipFormatter.prepareSignature
                        |> (fun content -> U2.C2 { Language = "fsharp"; Value = content })
                        U2.C1 formattedDocComment
                        match tooltipResult.SymbolInfo with
                        | TryGetToolTipEnhancedResult.Keyword _ -> ()
                        | TryGetToolTipEnhancedResult.Symbol symbolInfo when showExternalDocumentation ->
                          TipFormatter.renderShowDocumentationLink
                            tooltipInfo.HasTruncatedExamples
                            symbolInfo.XmlDocSig
                            symbolInfo.Assembly
                          |> CommandResponse.addDocumentationLinkContext linkContext
                          |> U2.C1
                        | TryGetToolTipEnhancedResult.Symbol _ -> ()
                        // Display each footer line as a separate line
                        yield! tooltipResult.Footer |> TipFormatter.prepareFooterLines |> Array.map U2.C1
                      |]

                  Range = None
                }

              return (Some response)

            | TipFormatter.TipFormatterResult.Error error ->
              let contents = [| U2.C1 "<Note>"; U2.C1 error |]

              let response =
                {
                  Contents = U3.C3 contents
                  Range = None
                }

              return (Some response)

            | TipFormatter.TipFormatterResult.None -> return None

          | None -> return None

        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentHover Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.TextDocumentPrepareRename p =
      asyncResult {
        logger.info (
          Log.setMessage "TextDocumentOnPrepareRename Request: {params}"
          >> Log.addContextDestructured "params" p
        )

        let (filePath, pos) = getFilePathAndPosition p
        let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr
        let! lineStr = volatileFile.Source |> tryGetLineStr pos |> Result.lineLookupErr
        let! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

        let! (_, _, range) =
          Commands.renameSymbolRange state.GetDeclarationLocation false pos lineStr volatileFile.Source tyRes
          |> AsyncResult.mapError (fun msg -> Error.InvalidParams msg)

        return range |> fcsRangeToLsp |> U3.C1 |> Some
      }

    override x.TextDocumentRename(p: RenameParams) =
      asyncResult {
        let tags = [ "RenameParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentRename Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let (filePath, pos) = LspHelpers.Extensions.getFilePathAndPosition p
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr
          let! lineStr = volatileFile.Source |> tryGetLineStr pos |> Result.lineLookupErr
          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

          // validate name and surround with backticks if necessary
          let! newName =
            Commands.adjustRenameSymbolNewName pos lineStr tyRes p.NewName
            |> AsyncResult.mapError (fun msg -> Error.InvalidParams msg)

          // safety check: rename valid?
          let! _ =
            Commands.renameSymbolRange state.GetDeclarationLocation false pos lineStr volatileFile.Source tyRes
            |> AsyncResult.mapError (fun msg -> Error.InvalidParams msg)

          let! ranges =
            state.SymbolUseWorkspace(true, true, true, pos, lineStr, volatileFile.Source, tyRes)
            |> AsyncResult.mapError (fun msg -> Error.InvalidParams msg)

          let! documentChanges =
            ranges
            |> Seq.map (fun kvp ->
              async {
                let file: string<LocalPath> = kvp.Key
                let! fileContent = state.GetOpenFileOrRead file

                match fileContent with
                | Error _ ->
                  // Skip files that cannot be read locally. This can happen for
                  // SourceLinked virtual paths from external packages (e.g., /_/src/Server.fs),
                  // which are referenced by FCS but do not exist on the developer's machine.
                  // Applying edits to unreadable files would cause client errors.
                  return None
                | Ok volatileFile ->
                  // FCS incorrectly returns `get` and `set` accessor keywords as symbol uses
                  // of the property when explicit getter/setter syntax is used, e.g.
                  //   member this.Prop with get () = ... and set v = ...
                  // It may also return duplicate ranges for the property name itself.
                  // Filter and deduplicate to avoid spurious renames and overlapping edits.
                  let filteredRanges =
                    kvp.Value
                    |> Array.filter (fun range ->
                      match volatileFile.Source.GetText(range) with
                      | Ok text -> text <> "get" && text <> "set"
                      | Error _ -> true)
                    |> Array.distinctBy (fun r -> r.StartLine, r.StartColumn)

                  let edits =
                    filteredRanges
                    |> Array.map (fun range ->
                      let range = fcsRangeToLsp range
                      U2.C1 { Range = range; NewText = newName })

                  return
                    Some
                      {
                        TextDocument =
                          {
                            Uri = Path.FilePathToUri(UMX.untag file)
                            Version = Some volatileFile.Version
                          }
                        Edits = edits
                      }
              })
            |> Async.parallel75
            |> Async.map (Array.choose id)


          return
            state.ClientCapabilities
            |> Option.map (fun clientCapabilities -> WorkspaceEdit.Create(documentChanges, clientCapabilities))

        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentRename Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.TextDocumentDefinition(p: DefinitionParams) =
      asyncResult {
        let tags = [ "DefinitionParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentDefinition Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let (filePath, pos) = getFilePathAndPosition p
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr

          let! lineStr = volatileFile.Source |> tryGetLineStr pos |> Result.lineLookupErr
          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

          let! decl =
            Commands.findDeclaration
              (fun file -> state.GetProjectOptionsForFile file)
              (fun file -> state.GetTypeCheckResultsForFile file)
              tyRes
              pos
              lineStr
            |> AsyncResult.ofStringErr

          return decl |> findDeclToLspLocation |> U2.C1 |> U2.C1 |> Some
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentDefinition Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.TextDocumentTypeDefinition(p: TypeDefinitionParams) =
      asyncResult {
        let tags = [ "TypeDefinitionParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentTypeDefinition Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let (filePath, pos) = getFilePathAndPosition p

          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr
          let! lineStr = volatileFile.Source |> tryGetLineStr pos |> Result.lineLookupErr
          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr
          let! decl = tyRes.TryFindTypeDeclaration pos lineStr |> AsyncResult.ofStringErr
          return decl |> findDeclToLspLocation |> U2.C1 |> U2.C1 |> Some
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentTypeDefinition Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.TextDocumentReferences(p: ReferenceParams) =
      asyncResult {
        let tags = [ "ReferenceParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentReferences Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let (filePath, pos) = getFilePathAndPosition p
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr
          let! lineStr = tryGetLineStr pos volatileFile.Source |> Result.lineLookupErr
          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

          let! usages =
            state.SymbolUseWorkspace(true, true, false, pos, lineStr, volatileFile.Source, tyRes)
            |> AsyncResult.mapError (fun s -> Error.InternalError s)

          let references =
            usages.Values |> Seq.collect (Seq.map fcsRangeToLspLocation) |> Seq.toArray

          return Some references
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentReferences Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.TextDocumentDocumentHighlight(p: DocumentHighlightParams) =
      asyncResult {
        let tags = [ "DocumentHighlightParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentDocumentHighlight Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let (filePath, pos) = getFilePathAndPosition p
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr
          let! lineStr = tryGetLineStr pos volatileFile.Source |> Result.lineLookupErr
          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

          match
            tyRes.TryGetSymbolUseAndUsages pos lineStr
            |> Result.bimap CoreResponse.Res CoreResponse.InfoRes
          with
          | CoreResponse.InfoRes _msg -> return None
          | CoreResponse.ErrorRes msg -> return! LspResult.internalError msg
          | CoreResponse.Res(_symbol, uses) ->
            return
              uses
              |> Array.map (fun s ->
                {
                  DocumentHighlight.Range = fcsRangeToLsp s.Range
                  Kind = None
                })
              |> Some
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentDocumentHighlight Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg

      }

    override x.TextDocumentImplementation(p: ImplementationParams) =
      asyncResult {
        let tags = [ "ImplementationParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentImplementation Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let (filePath, pos) = getFilePathAndPosition p
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr
          let! lineStr = tryGetLineStr pos volatileFile.Source |> Result.lineLookupErr
          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

          let getProjectOptions file =
            state.GetProjectOptionsForFile file
            |> AsyncResult.bimap id (fun e ->
              logger.warn (
                Log.setMessage "TextDocumentImplementation: could not get project options for {file}: {error}"
                >> Log.addContextDestructured "file" file
                >> Log.addContextDestructured "error" e
              )

              failwith e)

          let getUsesOfSymbol (filePath, opts: _ list, symbol: FSharpSymbol) =
            state.GetUsesOfSymbol(filePath, opts, symbol)

          let getAllProjects () =
            state.GetFilesToProject()
            |> Async.map (
              Array.map (fun (file, proj) -> UMX.untag file, AVal.force proj.FSharpProjectCompilerOptions)
              >> Array.toList
            )

          let! res =
            Commands.symbolImplementationProject
              getProjectOptions
              getUsesOfSymbol
              getAllProjects
              state.GetParseResults
              tyRes
              pos
              lineStr
            |> AsyncResult.ofCoreResponse

          match res with
          | None -> return None
          | Some res ->
            let ranges: FSharp.Compiler.Text.Range[] =
              match res with
              | LocationResponse.Use(_, uses) -> uses |> Array.map (fun u -> u.Range)

            let mappedRanges = ranges |> Array.map fcsRangeToLspLocation

            match mappedRanges with
            | [||] -> return None
            | [| single |] -> return Some(U2.C1(U2.C1 single))
            | multiple -> return Some(U2.C1(U2.C2 multiple))
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentImplementation Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.TextDocumentDocumentSymbol(p: DocumentSymbolParams) =
      asyncResult {
        let tags = [ "DocumentSymbolParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentDocumentSymbol Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let fn = p.TextDocument.GetFilePath() |> Utils.normalizePath
          let! decls = state.GetDeclarations fn |> AsyncResult.ofStringErr

          return
            decls
            |> Array.collect (getDocumentSymbols state.GlyphToSymbolKind)
            |> U2.C2
            |> Some
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentDocumentSymbol Request Errored {p}"
            >> Log.addContextDestructured "p" p
            >> Log.addExn e

          return! returnException e logCfg
      }


    override __.WorkspaceSymbol(symbolRequest: WorkspaceSymbolParams) =
      asyncResult {
        let tags = [ "WorkspaceSymbolParams", box symbolRequest ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "WorkspaceSymbol Request: {params}"
            >> Log.addContextDestructured "params" symbolRequest
          )

          let glyphToSymbolKind = state.GlyphToSymbolKind

          let! decls = state.GetAllDeclarations()

          let res =
            decls
            |> Array.collect (fun (p, ns) ->
              let uri = Path.LocalPathToUri p

              ns
              |> Array.collect (fun n -> getWorkspaceSymbols uri glyphToSymbolKind n (applyQuery symbolRequest.Query)))
            |> U2.C2
            |> Some

          return res
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "WorkspaceSymbol Request Errored {p}"
            >> Log.addContextDestructured "p" symbolRequest

          return! returnException e logCfg
      }

    override x.TextDocumentFormatting(p: DocumentFormattingParams) =
      asyncResult {
        let tags = [ "DocumentFormattingParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          let doc = p.TextDocument
          let fileName = doc.GetFilePath() |> Utils.normalizePath

          let action () =
            logger.info (
              Log.setMessage "TextDocumentFormatting Request: {params}"
              >> Log.addContextDestructured "params" p
            )

            let tryGetFileCheckerOptionsWithLines file = state.GetOpenFileSource file
            let formatDocumentAsync x = fantomasService.FormatDocumentAsync x
            Commands.formatDocument tryGetFileCheckerOptionsWithLines formatDocumentAsync fileName

          let handlerFormattedDoc (sourceText: IFSACSourceText, formatted: string) =
            let range =
              let zero = { Line = 0u; Character = 0u }
              let lastPos = sourceText.LastFilePosition

              {
                Start = zero
                End = fcsPosToLsp lastPos
              }

            [| { Range = range; NewText = formatted } |]

          return! x.HandleFormatting(fileName, action, handlerFormattedDoc, (fun (_, _, _) -> [||]))
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentFormatting Request Errored {p}"
            >> Log.addContextDestructured "p" p
            >> Log.addExn e

          return! returnException e logCfg
      }

    override x.TextDocumentRangeFormatting(p: DocumentRangeFormattingParams) =
      asyncResult {
        let tags = [ "DocumentRangeFormattingParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          let doc = p.TextDocument
          let fileName = doc.GetFilePath() |> Utils.normalizePath

          let action () =
            logger.info (
              Log.setMessage "TextDocumentRangeFormatting Request: {params}"
              >> Log.addContextDestructured "params" p
            )

            let range =
              FormatSelectionRange(
                int p.Range.Start.Line + 1,
                int p.Range.Start.Character,
                int p.Range.End.Line + 1,
                int p.Range.End.Character
              )

            let tryGetFileCheckerOptionsWithLines file = state.GetOpenFileSource file
            let formatSelectionAsync x = fantomasService.FormatSelectionAsync x
            Commands.formatSelection tryGetFileCheckerOptionsWithLines formatSelectionAsync fileName range


          let handlerFormattedRangeDoc (_sourceText: IFSACSourceText, formatted: string, range: FormatSelectionRange) =
            let range =
              {
                Start =
                  {
                    Line = uint32 range.StartLine - 1u
                    Character = uint32 range.StartColumn
                  }
                End =
                  {
                    Line = uint32 range.EndLine - 1u
                    Character = uint32 range.EndColumn
                  }
              }

            [| { Range = range; NewText = formatted } |]


          return! x.HandleFormatting(fileName, action, (fun (_, _) -> [||]), handlerFormattedRangeDoc)
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentRangeFormatting Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }


    override x.TextDocumentCodeAction(codeActionParams: CodeActionParams) =
      asyncResult {
        let tags = [ "CodeActionParams", box codeActionParams ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentCodeAction Request: {params}"
            >> Log.addContextDestructured "params" codeActionParams
          )

          let (fixes: Async<Result<Fix list, string>[]>) =
            state.Codefixes
            |> Array.map (fun codeFix ->
              async {
                try
                  return! codeFix codeActionParams
                with
                | Cancelled e ->
                  ExceptionDispatchInfo.Capture(e).Throw()
                  return failwith "Unreachable"
                | e ->
                  logger.error (
                    Log.setMessage "Exception in CodeFix: {error}"
                    >> Log.addContextDestructured "error" (e.Message)
                    >> Log.addExn e
                  )

                  return Ok []
              })
            |> Async.parallel75

          let! fixes = fixes
          let (actions: Fix list[], errors: string[]) = Array.partitionResults fixes
          let actions = actions |> List.concat

          if errors.Length <> 0 then
            logger.trace (
              Log.setMessage
                "Errors while processing code action request for {file} with {context} at {range}: {errors}"
              >> Log.addContextDestructured "file" codeActionParams.TextDocument.Uri
              >> Log.addContextDestructured "context" codeActionParams.Context
              >> Log.addContextDestructured "range" codeActionParams.Range
              >> Log.addContextDestructured "errors" errors
            )

          let tryGetFileVersion filePath =
            async {
              let! foo = state.GetOpenFileOrRead filePath
              return foo |> Option.ofResult |> Option.map (fun (f) -> f.Version)
            }

          let! clientCapabilities =
            state.ClientCapabilities
            |> Result.ofOption (fun () -> "ClientCapabilities not available")
            |> Result.ofStringErr

          match actions with
          | [] -> return None
          | actions ->
            let! fixes =
              actions
              |> List.map (CodeAction.OfFix tryGetFileVersion clientCapabilities)
              |> Async.parallel75

            return Some(fixes |> Array.map U2.C2)
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentCodeAction Request Errored {p}"
            >> Log.addContextDestructured "p" codeActionParams

          return! returnException e logCfg
      }

    override __.TextDocumentCodeLens(p: CodeLensParams) =
      asyncResult {
        let tags = [ "CodeLensParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentCodeLens Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let fn = p.TextDocument.GetFilePath() |> Utils.normalizePath
          let! decls = state.GetDeclarations fn |> AsyncResult.ofStringErr

          let config = state.Config

          let res =
            [|
              if config.LineLens.Enabled <> "replaceCodeLens" then
                if config.CodeLenses.Signature.Enabled then
                  yield! decls |> Array.collect (getCodeLensInformation p.TextDocument.Uri "signature")
              if config.CodeLenses.References.Enabled then
                yield! decls |> Array.collect (getCodeLensInformation p.TextDocument.Uri "reference")
            |]

          match res with
          | [||] -> return None
          | res -> return Some res

        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentCodeLens Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.CodeLensResolve(p: CodeLens) =
      logger.info (
        Log.setMessage "CodeLensResolve Request: {params}"
        >> Log.addContextDestructured "params" p
      )

      let handler (f) (arg: CodeLens) : Async<LspResult<CodeLens>> =
        asyncResult {

          let tags = [ "CodeLens", box p ]
          use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

          let pos = protocolPosToPos arg.Range.Start

          let data = arg.Data.Value.ToObject<string[]>()

          let filePath = Path.FileUriToLocalPath data.[0] |> Utils.normalizePath

          try
            let! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr


            logger.info (
              Log.setMessage "CodeLensResolve - Cached typecheck results now available for {file}."
              >> Log.addContextDestructured "file" filePath
            )

            let! (sourceText: IFSACSourceText) =
              state.GetOpenFileSource filePath |> AsyncResult.ofStringErr

            let! lineStr = sourceText |> tryGetLineStr pos |> Result.lineLookupErr

            let typ = data.[1]
            let! r = Async.Catch(f arg pos tyRes sourceText lineStr typ filePath)

            match r with
            | Choice1Of2(r: LspResult<CodeLens option>) ->
              match r with
              | Ok(Some r) -> return r
              | _ -> return Unchecked.defaultof<_>
            | Choice2Of2 e ->
              logger.error (
                Log.setMessage "CodeLensResolve - Child operation failed for {file}"
                >> Log.addContextDestructured "file" filePath
                >> Log.addExn e
              )

              let title = if typ = "signature" then "" else "0 References"

              let codeLens =
                { p with
                    Command =
                      Some
                        {
                          Title = title
                          Command = ""
                          Arguments = None
                        }
                }

              return codeLens
          with e ->
            trace |> Tracing.recordException e

            let logCfg =
              Log.setMessage "CodeLensResolve - Operation failed on {file}"
              >> Log.addContextDestructured "file" filePath

            return! returnException e logCfg
        }

      let writePayload (sourceFile: string<LocalPath>, triggerPos: pos, usageLocations: range[]) =
        Some
          [|
            Json.fromObject (Path.LocalPathToUri sourceFile)
            Json.fromObject (fcsPosToLsp triggerPos)
            Json.fromObject (usageLocations |> Array.map fcsRangeToLspLocation)
          |]

      handler
        (fun p pos tyRes sourceText lineStr typ file ->
          async {
            if typ = "signature" then
              match
                Debug.measure "TryGetSignatureData" (fun () ->
                  tyRes.TryGetSignatureData pos lineStr
                  |> Result.bimap CoreResponse.Res CoreResponse.ErrorRes)
              with
              | CoreResponse.InfoRes msg
              | CoreResponse.ErrorRes msg ->
                logger.error (
                  Log.setMessage "CodeLensResolve - error on file {file}"
                  >> Log.addContextDestructured "file" file
                  >> Log.addContextDestructured "error" msg
                )

                return { p with Command = None } |> Some |> LspResult.success
              | CoreResponse.Res(typ, parms, _) ->
                let formatted = SignatureData.formatSignature typ parms

                let cmd =
                  {
                    Title = formatted
                    Command = ""
                    Arguments = None
                  }

                return { p with Command = Some cmd } |> Some |> LspResult.success
            elif typ = "reference" then
              let! uses =
                state.SymbolUseWorkspace(false, true, false, pos, lineStr, sourceText, tyRes)
                |> AsyncResult.mapError (fun s -> Error.InternalError s)

              match uses with
              | Error msg ->
                logger.error (
                  Log.setMessage "CodeLensResolve - error getting symbol use for {file}"
                  >> Log.addContextDestructured "file" file
                  >> Log.addContextDestructured "error" msg
                )

                return
                  LspResult.success (
                    Some
                      { p with
                          Command =
                            Some
                              {
                                Title = ""
                                Command = ""
                                Arguments = None
                              }
                      }
                  )

              | Ok uses ->
                let allUses = uses.Values |> Array.concat

                let cmd =
                  if Array.isEmpty allUses then
                    {
                      Title = "0 References"
                      Command = ""
                      Arguments = None
                    }
                  else
                    {
                      Title = $"%d{allUses.Length} References"
                      Command = "fsharp.showReferences"
                      Arguments = writePayload (file, pos, allUses)
                    }

                return { p with Command = Some cmd } |> Some |> LspResult.success
            else
              logger.error (
                Log.setMessage "CodeLensResolve - unknown type {file} - {typ}"
                >> Log.addContextDestructured "file" file
                >> Log.addContextDestructured "typ" typ
              )

              return { p with Command = None } |> Some |> LspResult.success
          })
        p

    override __.WorkspaceDidChangeWatchedFiles(p: DidChangeWatchedFilesParams) =
      async {

        let tags = [ "DidChangeWatchedFilesParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "WorkspaceDidChangeWatchedFiles Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          for c in p.Changes do
            if c.Type = FileChangeType.Deleted then
              do! state.ForgetDocument c.Uri
        with e ->
          trace |> Tracing.recordException e

          logException
            e
            (Log.setMessage "WorkspaceDidChangeWatchedFiles Request Errored {p}"
             >> Log.addContextDestructured "p" p)
      }

    override __.WorkspaceDidChangeConfiguration(p: DidChangeConfigurationParams) =
      async {
        let tags = [ "DidChangeConfigurationParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "WorkspaceDidChangeConfiguration Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let dto =
            p.Settings
            |> Server.deserialize<FSharpConfigRequest>
            |> (fun f -> f.FSharp)
            |> Option.map AdaptiveFSharpLspServer.oldOrNewExtraParams

          match Option.bind fst dto with
          | Some message -> do! lspClient.WindowShowMessage message
          | None -> ()

          dto
          |> Option.map snd
          |> Option.iter (fun fsharpConfig ->
            let c = state.Config
            let c = c.AddDto fsharpConfig
            state.Config <- c)

        with e ->
          trace |> Tracing.recordException e

          logException
            e
            (Log.setMessage "WorkspaceDidChangeConfiguration Request Errored {p}"
             >> Log.addContextDestructured "p" p)
      }

    override __.TextDocumentFoldingRange(rangeP: FoldingRangeParams) =
      asyncResult {
        let tags = [ "FoldingRangeParams", box rangeP ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentFoldingRange Request: {params}"
            >> Log.addContextDestructured "params" rangeP
          )

          let file = rangeP.TextDocument.GetFilePath() |> Utils.normalizePath

          let getParseResultsForFile file =
            asyncResult {
              let! sourceText = state.GetOpenFileSource file
              and! parseResults = state.GetParseResults file
              return sourceText, parseResults
            }

          let! scopes =
            Commands.scopesForFile getParseResultsForFile file |> AsyncResult.ofStringErr

          return scopes |> Seq.map Structure.toFoldingRange |> Set.ofSeq |> Array.ofSeq |> Some
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentFoldingRange Request Errored {p}"
            >> Log.addContextDestructured "p" rangeP

          return! returnException e logCfg
      }

    override __.TextDocumentSelectionRange(selectionRangeP: SelectionRangeParams) =
      asyncResult {
        let tags = [ "SelectionRangeParams", box selectionRangeP ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentSelectionRange Request: {params}"
            >> Log.addContextDestructured "params" selectionRangeP
          )

          let rec mkSelectionRanges =
            function
            | [] -> None
            | r :: xs ->
              Some
                {
                  Range = fcsRangeToLsp r
                  Parent = mkSelectionRanges xs
                }

          let file = selectionRangeP.TextDocument.GetFilePath() |> Utils.normalizePath

          let poss = selectionRangeP.Positions |> Array.map protocolPosToPos

          let getParseResultsForFile file =
            asyncResult {
              let! parseResults = state.GetParseResults file
              return parseResults
            }

          let! ranges =
            Commands.getRangesAtPosition getParseResultsForFile file poss
            |> AsyncResult.ofStringErr

          return ranges |> Array.choose mkSelectionRanges |> Some
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentSelectionRange Request Errored {p}"
            >> Log.addContextDestructured "p" selectionRangeP

          return! returnException e logCfg
      }

    override x.TextDocumentSemanticTokensFull(p: SemanticTokensParams) : AsyncLspResult<SemanticTokens option> =
      asyncResult {
        let tags = [ "SemanticTokensParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentSemanticTokensFull request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let fn = p.TextDocument.GetFilePath() |> Utils.normalizePath
          return! x.handleSemanticTokens fn None

        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentSemanticTokensFull Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }



    override x.TextDocumentSemanticTokensRange(p: SemanticTokensRangeParams) : AsyncLspResult<SemanticTokens option> =
      asyncResult {
        let tags = [ "SemanticTokensRangeParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentSemanticTokensRange request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let fn = p.TextDocument.GetFilePath() |> Utils.normalizePath
          let fcsRange = protocolRangeToRange (UMX.untag fn) p.Range
          return! x.handleSemanticTokens fn (Some fcsRange)
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentSemanticTokensRange Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.TextDocumentInlayHint(p: InlayHintParams) : AsyncLspResult<InlayHint[] option> =
      asyncResult {
        let tags = [ "InlayHintParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentInlayHint Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let filePath = p.TextDocument.GetFilePath() |> Utils.normalizePath
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr

          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

          let fcsRange = protocolRangeToRange (UMX.untag filePath) p.Range
          let config = state.Config

          let! hints =
            Commands.InlayHints(
              volatileFile.Source,
              tyRes,
              fcsRange,
              showTypeHints = config.InlayHints.typeAnnotations,
              showParameterHints = config.InlayHints.parameterNames
            )

          let getTooltip (h: InlayHints.Hint) =
            let hideTypeAnnotations = "fsharp.inlayHints.hideTypeAnnotations"
            let hideParameterNames = "fsharp.inlayHints.hideParameterNames"
            let hideAll = "fsharp.inlayHints.hideAll"
            let setToToggle = "fsharp.inlayHints.setToToggle"
            let disableLongTooltip = "fsharp.inlayHints.disableLongTooltip"

            if config.InlayHints.disableLongTooltip then
              h.Tooltip |> Option.map U2.C1
            else
              let lines = ResizeArray()

              let hideCommand =
                match h.Kind with
                | InlayHints.HintKind.Type -> hideTypeAnnotations
                | InlayHints.HintKind.Parameter -> hideParameterNames

              lines.Add $"To hide these hints, [click here](command:{hideCommand})."
              lines.Add $"To hide *ALL* hints, [click here](command:{hideAll})."

              // We don't have access to generic VSCode config so we don't know what inlay hints mode is used
              // if not isSetToToggle && toggleSupported then
              lines.Add
                $"Hints can also be hidden by default, and shown when Ctrl/Cmd+Alt is pressed. To do this, [click here](command:{setToToggle})."

              lines.Add $"Finally, to dismiss this long tooltip forever, [click here](command:{disableLongTooltip})."

              h.Tooltip
              |> Option.iter (fun t ->
                lines.Add ""
                lines.Add(t))

              String.concat "\n" lines
              |> fun line ->
                {
                  Kind = MarkupKind.Markdown
                  Value = line
                }
                |> U2.C2
                |> Some

          let hints: InlayHint[] =
            hints
            |> Array.map (fun h ->
              {
                Position = fcsPosToLsp h.Pos
                Label = U2.C1 h.Text
                Kind =
                  match h.Kind with
                  | InlayHints.HintKind.Type -> Types.InlayHintKind.Type
                  | InlayHints.HintKind.Parameter -> Types.InlayHintKind.Parameter
                  |> Some
                TextEdits =
                  match h.Insertions with
                  | None -> None
                  | Some insertions ->
                    insertions
                    |> Array.map (fun insertion ->
                      {
                        Range = fcsPosToProtocolRange insertion.Pos
                        NewText = insertion.Text
                      })
                    |> Some
                Tooltip = getTooltip h
                PaddingLeft =
                  match h.Kind with
                  | InlayHints.HintKind.Type -> Some true
                  | _ -> None
                PaddingRight =
                  match h.Kind with
                  | InlayHints.HintKind.Parameter -> Some true
                  | _ -> None
                Data = None
              })

          return (Some hints)
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentInlayHint Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.TextDocumentInlineValue(p: InlineValueParams) =
      asyncResult {
        let tags = [ "InlineValueParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TextDocumentInlineValue Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let filePath = p.TextDocument.GetFilePath() |> Utils.normalizePath
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr


          let! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

          let! pipelineHints = Commands.inlineValues volatileFile.Source tyRes

          let hints =
            pipelineHints
            |> Array.map (fun (pos, lineHints) ->
              {
                InlineValueText.Range = fcsPosToProtocolRange pos
                Text = lineHints
              }
              |> U3.C1)
            |> Some

          return hints
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TextDocumentInlineValue Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    //unsupported -- begin
    override x.CodeActionResolve(p) = x.logUnimplementedRequest p

    override x.DocumentLinkResolve(p) = x.logUnimplementedRequest p

    override x.Exit() = x.logIgnoredNotification (())

    override x.InlayHintResolve p = x.logUnimplementedRequest p

    override x.TextDocumentDocumentColor p = x.logUnimplementedRequest p

    override x.TextDocumentColorPresentation p = x.logUnimplementedRequest p

    override x.TextDocumentDocumentLink p = x.logUnimplementedRequest p

    override x.TextDocumentOnTypeFormatting p = x.logUnimplementedRequest p

    override x.TextDocumentSemanticTokensFullDelta p = x.logUnimplementedRequest p

    override x.TextDocumentWillSave p = x.logIgnoredNotification p

    override x.TextDocumentWillSaveWaitUntil p = x.logUnimplementedRequest p

    override x.WorkspaceDidChangeWorkspaceFolders p = x.logIgnoredNotification p

    override x.WorkspaceDidCreateFiles p = x.logIgnoredNotification p

    override x.WorkspaceDidDeleteFiles p = x.logIgnoredNotification p

    override x.WorkspaceDidRenameFiles p = x.logIgnoredNotification p

    override x.WorkspaceExecuteCommand p = x.logUnimplementedRequest p

    override x.WorkspaceWillCreateFiles p = x.logUnimplementedRequest p

    override x.WorkspaceWillDeleteFiles p = x.logUnimplementedRequest p

    override x.WorkspaceWillRenameFiles p = x.logUnimplementedRequest p

    override x.CallHierarchyIncomingCalls(p: CallHierarchyIncomingCallsParams) =
      asyncResult {
        // IncomingCalls is a recursive "Find All References".
        let tags = [ "CallHierarchyIncomingCalls", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "CallHierarchyIncomingCalls Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let filePath = Path.FileUriToLocalPath p.Item.Uri |> Utils.normalizePath
          let pos = protocolPosToPos p.Item.SelectionRange.Start
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr
          let! lineStr = tryGetLineStr pos volatileFile.Source |> Result.lineLookupErr
          // Incoming file may not be "Opened" so we need to force a typecheck
          let! tyRes = state.GetTypeCheckResultsForFile filePath |> AsyncResult.ofStringErr


          let locationToCallHierarchyItem (loc: Location) =
            asyncOption {

              let fn = loc.Uri |> Path.FileUriToLocalPath |> Utils.normalizePath

              // Don't process ourselves
              if fn = filePath && p.Item.SelectionRange.Start = loc.Range.Start then
                do! None

              let! parseResults = state.GetParseResults fn |> Async.map Result.toOption

              let! (fullBindingRange, glyph, bindingIdents) =
                tryFindEnclosingCaller (protocolPosToPos loc.Range.Start) parseResults.ParseTree

              // We only want to use the last identifiers range because if we have a member like `self.MyMember`
              // F# Find Usages only works with the last identifier's range so we want to use `MyMember`.
              let! endRange = bindingIdents |> Seq.tryLast

              // The name of the binding itself is a declaration, like an implementation of an abstract member, not a call
              if fcsRangeToLsp endRange.idRange = loc.Range then
                do! None

              // However we still want to display that whole name.
              let name = bindingIdents |> Seq.map (fun x -> x.idText) |> String.concat "."

              let retVals =
                {
                  From =
                    {
                      Name = name
                      Kind = (state.GlyphToSymbolKind) glyph |> Option.defaultValue SymbolKind.Method
                      Tags = None
                      Detail = Some(sprintf $"From {Path.GetFileName(UMX.untag fn)}")
                      Uri = loc.Uri
                      Range = fcsRangeToLsp fullBindingRange
                      SelectionRange = fcsRangeToLsp endRange.idRange
                      Data = None
                    }
                  FromRanges = [| loc.Range |]
                }

              return retVals
            }

          let! usages =
            state.SymbolUseWorkspace(true, true, false, pos, lineStr, volatileFile.Source, tyRes)
            |> AsyncResult.mapError (fun s -> JsonRpc.Error.InternalError s)

          let! references =
            usages.Values
            |> Seq.collect (Seq.map fcsRangeToLspLocation)
            |> Seq.toArray
            |> Array.map locationToCallHierarchyItem
            |> Async.parallel75
            |> Async.map (Array.choose id)

          // A caller is one item, with every place it calls from in `FromRanges`
          let incomingCalls =
            references
            |> Array.groupBy (fun call -> call.From)
            |> Array.map (fun (caller, calls) ->
              {
                From = caller
                FromRanges =
                  calls
                  |> Array.collect (fun call -> call.FromRanges)
                  |> Array.distinct
                  |> Array.sortBy (fun range -> range.Start.Line, range.Start.Character)
              })

          return Some incomingCalls
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "CallHierarchyIncomingCalls Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg

      }

    override x.CallHierarchyOutgoingCalls(p: CallHierarchyOutgoingCallsParams) =
      asyncResult {
        // OutgoingCalls finds all functions/methods called FROM the current symbol
        let tags = [ "CallHierarchyOutgoingCalls", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "CallHierarchyOutgoingCalls Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let filePath = Path.FileUriToLocalPath p.Item.Uri |> Utils.normalizePath
          let pos = protocolPosToPos p.Item.SelectionRange.Start
          let! tyRes = state.GetTypeCheckResultsForFile filePath |> AsyncResult.ofStringErr
          let! parseResults = state.GetParseResults filePath |> AsyncResult.ofStringErr

          // Find the binding that contains our position
          let containingBinding =
            (pos, parseResults.ParseTree)
            ||> ParsedInput.tryPickLast (fun _path node ->
              match node with
              | SyntaxNode.SynBinding(SynBinding(headPat = _pat; expr = expr) as binding) when
                Range.rangeContainsPos binding.RangeOfBindingWithRhs pos
                ->
                Some(binding.RangeOfBindingWithRhs, expr)
              | _ -> None)

          match containingBinding with
          | None -> return Some [||]
          | Some(bindingRange, _bodyExpr) ->

            // Get all symbol uses in the entire file
            let allSymbolUses = tyRes.GetCheckResults.GetAllUsesOfAllSymbolsInFile()

            // Filter to symbol uses within the function body, focusing only on calls
            let bodySymbolUses = getOutgoingCallsInBinding bindingRange pos allSymbolUses

            // Group symbol uses by the called symbol
            let groupedBySymbol = bodySymbolUses |> Array.groupBy (fun su -> su.Symbol.FullName)

            let createOutgoingCallItem (_symbolName: string, uses: FSharpSymbolUse[]) =
              asyncOption {
                if uses.Length = 0 then
                  do! None

                let representativeUse = uses.[0]
                let symbol = representativeUse.Symbol

                // Convert the ranges where this symbol is called
                let fromRanges = uses |> Array.map (fun u -> fcsRangeToLsp u.Range)

                // Resolve the target file and location using SourceLink for external symbols
                let! locationResult = tryResolveExternalSymbolLocation symbol

                let targetLocation =
                  match locationResult with
                  | ExternalSymbolLocationResult.LocalFile(localPath, declLoc) ->
                    let targetUri = Path.LocalPathToUri localPath
                    let symbolKind = getSymbolKind symbol
                    let displayName = symbol.DisplayName
                    let detail = $"In {System.IO.Path.GetFileName(UMX.untag localPath)}"

                    {
                      CallHierarchyItem.Name = displayName
                      Kind = symbolKind
                      Tags = None
                      Detail = Some detail
                      Uri = targetUri
                      Range = fcsRangeToLsp declLoc
                      SelectionRange = fcsRangeToLsp declLoc
                      Data = None
                    }

                  | ExternalSymbolLocationResult.SourceLinkFile(localPath, originalRange) ->
                    // SourceLink successfully fetched the file - use the local temp path
                    let targetUri = Path.LocalPathToUri localPath
                    let symbolKind = getSymbolKind symbol
                    let displayName = symbol.DisplayName
                    let detail = $"In {System.IO.Path.GetFileName(UMX.untag localPath)}"

                    {
                      CallHierarchyItem.Name = displayName
                      Kind = symbolKind
                      Tags = None
                      Detail = Some detail
                      Uri = targetUri
                      Range = fcsRangeToLsp originalRange
                      SelectionRange = fcsRangeToLsp originalRange
                      Data = None
                    }

                  | ExternalSymbolLocationResult.External(assemblyName, declLoc) ->
                    // External symbol without SourceLink - provide what info we can
                    let symbolKind = getSymbolKind symbol
                    let displayName = symbol.DisplayName
                    let detail = $"In {assemblyName}"

                    // Use the original declaration location but note it's external
                    // The URI won't be navigable but at least provides context
                    let targetUri = Path.LocalPathToUri(Utils.normalizePath declLoc.FileName)

                    {
                      CallHierarchyItem.Name = displayName
                      Kind = symbolKind
                      Tags = None
                      Detail = Some detail
                      Uri = targetUri
                      Range = fcsRangeToLsp declLoc
                      SelectionRange = fcsRangeToLsp declLoc
                      Data = None
                    }

                  | ExternalSymbolLocationResult.NoLocation ->
                    // Symbol without declaration location (e.g., built-in functions)

                    {
                      CallHierarchyItem.Name = symbol.DisplayName
                      Kind = getSymbolKind symbol
                      Tags = None
                      Detail = Some "Built-in"
                      Uri = p.Item.Uri // Use current file as fallback
                      Range = p.Item.Range
                      SelectionRange = p.Item.SelectionRange
                      Data = None
                    }

                return
                  {
                    CallHierarchyOutgoingCall.To = targetLocation
                    FromRanges = fromRanges
                  }
              }

            let! outgoingCalls =
              groupedBySymbol
              |> Array.map createOutgoingCallItem
              |> Async.parallel75
              |> Async.map (Array.choose id)

            return Some outgoingCalls

        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "CallHierarchyOutgoingCalls Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.TextDocumentPrepareCallHierarchy(p: CallHierarchyPrepareParams) =
      asyncResult {
        let tags = [ "CallHierarchyPrepareParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "CallHierarchyPrepareParams Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let (filePath, pos) =
            { new ITextDocumentPositionParams with
                member __.TextDocument = p.TextDocument
                member __.Position = p.Position
            }
            |> getFilePathAndPosition

          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr
          let! lineStr = tryGetLineStr pos volatileFile.Source |> Result.lineLookupErr
          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

          let! decl =
            tyRes.TryFindDeclaration pos lineStr FindDeclarationPreference.Implementation
            |> AsyncResult.ofStringErr

          let! lexedResult =
            Lexer.getSymbol (uint32 pos.Line) (uint32 pos.Column) lineStr SymbolLookupKind.Fuzzy [||]
            |> Result.ofOption (fun () -> "No symbol found")
            |> Result.ofStringErr

          let location = findDeclToLspLocation decl

          let returnValue: CallHierarchyItem[] =
            [|
              {
                Name = lexedResult.Text
                Kind = SymbolKind.Function
                Tags = None
                Detail = None
                Uri = location.Uri
                Range = location.Range
                SelectionRange = location.Range
                Data = None
              }
            |]

          return Some returnValue
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "CallHierarchyPrepareParams Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.TextDocumentPrepareTypeHierarchy p = x.logUnimplementedRequest p

    override x.TypeHierarchySubtypes p = x.logUnimplementedRequest p

    override x.TypeHierarchySupertypes p = x.logUnimplementedRequest p

    override x.TextDocumentDeclaration p = x.logUnimplementedRequest p

    override x.TextDocumentDiagnostic p = x.logUnimplementedRequest p

    override x.TextDocumentLinkedEditingRange p = x.logUnimplementedRequest p

    override x.TextDocumentMoniker p = x.logUnimplementedRequest p

    override x.WorkspaceDiagnostic p = x.logUnimplementedRequest p

    override x.WorkspaceSymbolResolve p = AsyncLspResult.success p

    //unsupported -- end

    // -----------------
    // FSharp Operations
    // -----------------

    override x.FSharpLiterateRequest(p: FSharpLiterateRequest) =
      logger.info (
        Log.setMessage "FSharpLiterateRequest Request: {params}"
        >> Log.addContextDestructured "params" p
      )

      Helpers.notImplemented

    override x.FSharpSignature(p: TextDocumentPositionParams) =
      asyncResult {

        let tags = [ "TextDocumentPositionParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpSignature Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let (filePath, pos) = getFilePathAndPosition p
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr

          let! lineStr = volatileFile.Source |> tryGetLineStr pos |> Result.lineLookupErr
          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr
          let tip = Commands.typesig tyRes pos lineStr

          return
            tip
            |> Option.map (fun tip ->
              {
                Content = CommandResponse.typeSig FsAutoComplete.JsonSerializer.writeJson tip
              })
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpSignature Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.FSharpSignatureData(p: TextDocumentPositionParams) =
      asyncResult {
        let tags = [ "TextDocumentPositionParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpSignatureData Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let pos =
            FSharp.Compiler.Text.Position.mkPos (int p.Position.Line) (int p.Position.Character + 2)

          let filePath = p.TextDocument.GetFilePath() |> Utils.normalizePath
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr
          let! lineStr = volatileFile.Source |> tryGetLineStr pos |> Result.lineLookupErr

          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

          let! (typ, parms, generics) =
            tyRes.TryGetSignatureData pos lineStr |> Result.ofStringErr

          return
            Some
              {
                Content = CommandResponse.signatureData FsAutoComplete.JsonSerializer.writeJson (typ, parms, generics)
              }

        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpSignatureData Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }


    override x.FSharpDocumentationGenerator(p: OptionallyVersionedTextDocumentPositionParams) =
      asyncResult {
        let tags = [ "OptionallyVersionedTextDocumentPositionParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpDocumentationGenerator Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let (filePath, pos) = getFilePathAndPosition p
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr

          let! lineStr = volatileFile.Source |> tryGetLineStr pos |> Result.lineLookupErr
          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

          match!
            Commands.GenerateXmlDocumentation(tyRes, pos, lineStr)
            |> AsyncResult.ofStringErr
          with
          | None -> return ()
          | Some {
                   InsertPosition = insertPos
                   InsertText = text
                 } ->

            let edit: ApplyWorkspaceEditParams =
              let doc: OptionalVersionedTextDocumentIdentifier =
                {
                  Uri = p.TextDocument.Uri
                  Version = Some p.TextDocument.Version
                }

              let edits =
                [|
                  U2.C1
                    {
                      Range = fcsPosToProtocolRange insertPos
                      NewText = text
                    }
                |]

              {
                Label = Some "Generate Xml Documentation"
                Edit =
                  {
                    DocumentChanges = Some [| U4.C1({ TextDocument = doc; Edits = edits }: TextDocumentEdit) |]
                    ChangeAnnotations = None
                    Changes = None
                  }
              }

            let! _ = lspClient.WorkspaceApplyEdit edit
            return ()

        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpDocumentationGenerator Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.FSharpLineLens(p: ProjectParms) =
      asyncResult {
        let tags = [ "ProjectParms", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpLineLense Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let fn = p.Project.GetFilePath() |> Utils.normalizePath

          let! decls = state.GetDeclarations fn |> AsyncResult.ofStringErr

          let decls = decls |> Array.map (fun d -> d, fn)

          return
            Some
              {
                Content = CommandResponse.declarations FsAutoComplete.JsonSerializer.writeJson decls
              }

        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpLineLense Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.FSharpWorkspaceLoad(p: WorkspaceLoadParms) =
      asyncResult {
        let tags = [ "WorkspaceLoadParms", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpWorkspaceLoad Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let projs =
            p.TextDocuments
            |> Array.map (fun t -> t.GetFilePath() |> Utils.normalizePath)
            |> HashSet.ofArray

          transact (fun () -> state.WorkspacePaths <- (WorkspaceChosen.Projs projs))
          let! _ = state.ParseAllFiles()

          return
            {
              Content = CommandResponse.workspaceLoad FsAutoComplete.JsonSerializer.writeJson true
            }

        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpWorkspaceLoad Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg

      }


    override __.FSharpWorkspacePeek(p: WorkspacePeekRequest) =
      asyncResult {
        let tags = [ "WorkspacePeekRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpWorkspacePeek Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let res =
            WorkspacePeek.peek p.Directory p.Deep (p.ExcludedDirs |> List.ofArray)
            |> CoreResponse.Res

          let res =
            match res with
            | CoreResponse.InfoRes msg
            | CoreResponse.ErrorRes msg -> LspResult.internalError msg
            | CoreResponse.Res found ->
              {
                Content = CommandResponse.workspacePeek FsAutoComplete.JsonSerializer.writeJson found
              }
              |> LspResult.success

          return! res
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpWorkspacePeek Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.FSharpProject(p: ProjectParms) =
      asyncResult {
        let tags = [ "ProjectParms", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpProject Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let paths = state.WorkspacePaths

          transact (fun () ->
            state.WorkspacePaths <-
              match paths with
              | WorkspaceChosen.Projs ps ->
                p.Project.GetFilePath()
                |> Utils.normalizePath
                |> ps.Add
                |> WorkspaceChosen.Projs
              | WorkspaceChosen.NotChosen ->
                p.Project.GetFilePath()
                |> Utils.normalizePath
                |> HashSet.single
                |> WorkspaceChosen.Projs)

          return! Helpers.notImplemented
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpWorkspacePeek Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg

      }

    override __.FSharpFsdn(p: FsdnRequest) =
      logger.info (
        Log.setMessage "FSharpFsdn Request: {params}"
        >> Log.addContextDestructured "params" p
      )
      // Hasn't been online for a long time
      Helpers.notImplemented

    override __.FSharpDotnetNewList(p: DotnetNewListRequest) =
      asyncResult {
        let tags = [ "DotnetNewListRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpDotnetNewList Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          match! Commands.DotnetNewList() |> AsyncResult.ofCoreResponse with
          | Some funcs ->
            return
              Some
                {
                  Content = CommandResponse.dotnetnewlist FsAutoComplete.JsonSerializer.writeJson funcs
                }
          | None -> return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpDotnetNewList Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.FSharpDotnetNewRun(p: DotnetNewRunRequest) =
      asyncResult {
        let tags = [ "DotnetNewRunRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpDotnetNewRun Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          do!
            Commands.DotnetNewRun p.Template p.Name p.Output []
            |> AsyncResult.ofCoreResponse
            |> AsyncResult.ignore<unit option, JsonRpc.Error> // mapping unit option to unit

          return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpDotnetNewRun Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.FSharpDotnetAddProject(p: DotnetProjectRequest) =
      asyncResult {
        let tags = [ "DotnetProjectRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpDotnetAddProject Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          if p.Target <> p.Reference then
            do!
              Commands.DotnetAddProject p.Target p.Reference
              |> AsyncResult.ofCoreResponse
              |> AsyncResult.ignore<unit option, JsonRpc.Error> // mapping unit option to unit

          return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpDotnetAddProject Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.FSharpDotnetRemoveProject(p: DotnetProjectRequest) =
      asyncResult {
        let tags = [ "DotnetProjectRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpDotnetRemoveProject Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          do!
            Commands.DotnetRemoveProject p.Target p.Reference
            |> AsyncResult.ofCoreResponse
            |> AsyncResult.ignore<unit option, JsonRpc.Error>

          return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpDotnetRemoveProject Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.FSharpDotnetSlnAdd(p: DotnetProjectRequest) =
      asyncResult {
        let tags = [ "DotnetProjectRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpDotnetSlnAdd Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          do!
            Commands.DotnetSlnAdd p.Target p.Reference
            |> AsyncResult.ofCoreResponse
            |> AsyncResult.ignore<unit option, JsonRpc.Error>

          return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpDotnetSlnAdd Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.FSharpHelp(p: TextDocumentPositionParams) =
      asyncResult {
        let tags = [ "TextDocumentPositionParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpHelp Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let (filePath, pos) = getFilePathAndPosition p
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr
          let! lineStr = volatileFile.Source |> tryGetLineStr pos |> Result.lineLookupErr
          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

          match! Commands.Help tyRes pos lineStr |> Result.ofCoreResponse with
          | Some t ->
            return
              Some
                {
                  Content = CommandResponse.help FsAutoComplete.JsonSerializer.writeJson t
                }
          | None -> return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpHelp Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.FSharpDocumentation(p: TextDocumentPositionParams) =
      asyncResult {
        let tags = [ "TextDocumentPositionParams", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpDocumentation Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let (filePath, pos) = getFilePathAndPosition p
          let! volatileFile = state.GetOpenFileOrRead filePath |> AsyncResult.ofStringErr
          let! lineStr = volatileFile.Source |> tryGetLineStr pos |> Result.lineLookupErr
          and! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr
          lastFSharpDocumentationTypeCheck <- Some tyRes

          let linkContext: CommandResponse.DocumentationLinkContext option =
            Some
              {
                FileName = filePath |> UMX.untag
                Line = int p.Position.Line
                Character = int p.Position.Character
              }

          match! Commands.FormattedDocumentation tyRes pos lineStr |> Result.ofCoreResponse with
          | Some(tip, xml, signature, footer, xmlKey) ->
            let tryResolveCref = tyRes.GetCrefResolver()

            return
              Some
                {
                  Content =
                    CommandResponse.formattedDocumentation
                      JsonSerializer.writeJson
                      state.Config.TooltipShowDocumentationLink
                      tryResolveCref
                      {|
                        Tip = tip
                        XmlSig = xml
                        Signature = signature
                        Footer = footer
                        XmlKey = xmlKey
                        LinkContext = linkContext
                      |}
                }
          | None -> return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpDocumentation Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.FSharpDocumentationSymbol(p: DocumentationForSymbolRequest) =
      asyncResult {
        let tags = [ "DocumentationForSymbolRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpDocumentationSymbol Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let! tyRes =
            asyncResult {
              match p.FileName with
              | Some fileName ->
                return!
                  state.GetOpenFileTypeCheckResults(Utils.normalizePath fileName)
                  |> AsyncResult.ofStringErr
              | None ->
                return!
                  lastFSharpDocumentationTypeCheck
                  |> Result.ofOption (fun () -> $"No typecheck results from FSharpDocumentation")
                  |> Result.ofStringErr
            }

          let linkContext: CommandResponse.DocumentationLinkContext option =
            match p.FileName, p.Line, p.Character with
            | Some fileName, Some line, Some character ->
              Some
                {
                  FileName = fileName |> Utils.normalizePath |> UMX.untag
                  Line = line
                  Character = character
                }
            | _ -> None

          match!
            Commands.FormattedDocumentationForSymbol tyRes p.XmlSig p.Assembly
            |> Result.ofCoreResponse
          with
          | None -> return None
          | Some(xml, assembly, xmlDoc, signature, footer, xmlKey) ->
            let tryResolveCref = tyRes.GetCrefResolver()

            return
              {
                Content =
                  CommandResponse.formattedDocumentationForSymbol
                    JsonSerializer.writeJson
                    state.Config.TooltipShowDocumentationLink
                    tryResolveCref
                    {|
                      Xml = xml
                      Assembly = assembly
                      XmlDoc = xmlDoc
                      Signature = signature
                      Footer = footer
                      XmlKey = xmlKey
                      LinkContext = linkContext
                    |}
              }
              |> Some
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpDocumentationSymbol Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.LoadAnalyzers(path) =
      async {

        use trace = fsacActivitySource.StartActivityForType(thisType)

        logger.info (
          Log.setMessage "LoadAnalyzers Request: {params}"
          >> Log.addContextDestructured "params" path
        )

        try
          // since the analyzer state handling code is in `updateConfig`, re-trigger it here
          state.LoadAnalyzers()

          return LspResult.success ()
        with e ->
          trace |> Tracing.recordException e
          Loggers.analyzers.error (Log.setMessage "Loading failed" >> Log.addExn e)
          return LspResult.success ()
      }

    override x.FSharpPipelineHints(p: FSharpPipelineHintRequest) =
      asyncResult {
        let tags = [ "FSharpPipelineHintRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FSharpPipelineHints Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let filePath = p.TextDocument.GetFilePath() |> Utils.normalizePath
          let! tyRes = state.GetOpenFileTypeCheckResults filePath |> AsyncResult.ofStringErr

          match!
            Commands.pipelineHints state.GetOpenFileSource tyRes
            |> AsyncResult.ofCoreResponse
          with
          | None -> return None
          | Some res ->
            return
              Some
                {
                  Content = CommandResponse.pipelineHint FsAutoComplete.JsonSerializer.writeJson res
                }
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FSharpPipelineHints Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.FsProjMoveFileUp(p: DotnetFileRequest) =
      asyncResult {
        let tags = [ "DotnetFileRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FsProjMoveFileUp Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          do!
            Commands.FsProjMoveFileUp p.FsProj p.FileVirtualPath
            |> AsyncResult.ofCoreResponse
            |> AsyncResult.ignore<unit option, JsonRpc.Error>

          return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FsProjMoveFileUp Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }


    override __.FsProjMoveFileDown(p: DotnetFileRequest) =
      asyncResult {
        let tags = [ "DotnetFileRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FsProjMoveFileDown Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          do!
            Commands.FsProjMoveFileDown p.FsProj p.FileVirtualPath
            |> AsyncResult.ofCoreResponse
            |> AsyncResult.ignore<unit option, JsonRpc.Error>

          return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FsProjMoveFileDown Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }


    override __.FsProjAddFileAbove(p: DotnetFile2Request) =
      asyncResult {
        let tags = [ "DotnetFile2Request", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FsProjAddFileAbove Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          do!
            Commands.addFileAbove p.FsProj p.FileVirtualPath p.NewFile
            |> AsyncResult.ofCoreResponse
            |> AsyncResult.ignore<unit option, JsonRpc.Error>

          return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FsProjAddFileAbove Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.FsProjAddFileBelow(p: DotnetFile2Request) =
      asyncResult {
        let tags = [ "DotnetFile2Request", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FsProjAddFileBelow Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          do!
            Commands.addFileBelow p.FsProj p.FileVirtualPath p.NewFile
            |> AsyncResult.ofCoreResponse
            |> AsyncResult.ignore<unit option, JsonRpc.Error>

          return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FsProjAddFileBelow Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override __.FsProjRenameFile(p: DotnetRenameFileRequest) =
      asyncResult {
        let tags = [ "DotnetRenameFileRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FsProjRenameFile Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          do!
            Commands.renameFile p.FsProj p.OldFileVirtualPath p.NewFileName
            |> AsyncResult.ofCoreResponse
            |> AsyncResult.ignore<unit option, JsonRpc.Error>

          return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FsProjRenameFile Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }


    override __.FsProjAddFile(p: DotnetFileRequest) =
      asyncResult {
        let tags = [ "DotnetFileRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FsProjAddFile Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          do!
            Commands.addFile p.FsProj p.FileVirtualPath
            |> AsyncResult.ofCoreResponse
            |> AsyncResult.ignore<unit option, JsonRpc.Error>

          return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FsProjAddFile Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override _.FsProjRemoveFile(p: DotnetFileRequest) =
      asyncResult {
        let tags = [ "DotnetFileRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FsProjRemoveFile Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let fullPath = Path.Combine(Path.GetDirectoryName p.FsProj, p.FileVirtualPath)

          do!
            Commands.removeFile p.FsProj p.FileVirtualPath
            |> AsyncResult.ofCoreResponse
            |> AsyncResult.ignore<unit option, JsonRpc.Error>

          let fileUri = Path.FilePathToUri fullPath
          do! state.ForgetDocument fileUri
          // diagnosticCollections.ClearFor fileUri

          return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FsProjRemoveFile Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override _.FsProjAddExistingFile(p: DotnetFileRequest) =
      asyncResult {
        let tags = [ "DotnetFileRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "FsProjAddExistingFile Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          do!
            Commands.addExistingFile p.FsProj p.FileVirtualPath
            |> AsyncResult.ofCoreResponse
            |> AsyncResult.ignore<unit option, JsonRpc.Error>

          return None
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "FsProjAddExistingFile Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override this.TestDiscoverTests() : Async<LspResult<PlainNotification option>> =
      asyncResult {
        use trace = fsacActivitySource.StartActivityForType(thisType)

        try
          logger.info (Log.setMessage "TestDiscoverTests Request")

          let! testDTOs =
            state.DiscoverTests()
            |> AsyncResult.mapError (fun msg -> JsonRpc.Error.InternalError msg)

          return
            Some
              {
                Content = CommandResponse.discoverTests FsAutoComplete.JsonSerializer.writeJson testDTOs
              }
        with e ->
          trace |> Tracing.recordException e

          let logCfg = Log.setMessage "TestDiscoverTests Request Errored"

          return! returnException e logCfg
      }

    override this.TestRunTests(p: TestRunRequest) : Async<LspResult<PlainNotification option>> =
      asyncResult {
        let tags = [ "TestRunRequest", box p ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "TestRunTests Request: {params}"
            >> Log.addContextDestructured "params" p
          )

          let! selection =
            TestServer.TestRunSelection.ofRequest p.TestCaseFilter p.TestIds
            |> Result.mapError (fun msg -> JsonRpc.Error.InvalidParams msg)

          let! testDTOs =
            state.RunTests p.LimitToProjects selection p.AttachDebugger
            |> AsyncResult.mapError (function
              | TestServer.TestRunError.InvalidRequest msg -> JsonRpc.Error.InvalidParams msg
              | TestServer.TestRunError.RunFailed msg -> JsonRpc.Error.InternalError msg)

          return
            Some
              {
                Content = CommandResponse.runTests FsAutoComplete.JsonSerializer.writeJson testDTOs
              }
        with e ->
          trace |> Tracing.recordException e

          let logCfg =
            Log.setMessage "TestRunTests Request Errored {p}"
            >> Log.addContextDestructured "p" p

          return! returnException e logCfg
      }

    override x.Dispose() = disposables.Dispose()

    member this.WindowWorkDoneProgressCancel(param: WorkDoneProgressCancelParams) : Async<unit> =
      async {

        let tags = [ "WorkDoneProgressCancelParams", box param ]
        use trace = fsacActivitySource.StartActivityForType(thisType, tags = tags)

        try
          logger.info (
            Log.setMessage "WorkDoneProgressCancel Request: {params}"
            >> Log.addContextDestructured "params" param.Token
          )

          state.CancelServerProgress param.Token

        with e ->
          trace |> Tracing.recordException e

          logException
            e
            (Log.setMessage "WorkDoneProgressCancel Request Errored {p}"
             >> Log.addContextDestructured "token" param.Token)

        return ()
      }

    member this.CancelRequest(_arg1: CancelParams) : Async<unit> = ignoreNotification
    member this.NotebookDocumentDidChange(_arg1: DidChangeNotebookDocumentParams) : Async<unit> = ignoreNotification
    member this.NotebookDocumentDidClose(_arg1: DidCloseNotebookDocumentParams) : Async<unit> = ignoreNotification
    member this.NotebookDocumentDidOpen(_arg1: DidOpenNotebookDocumentParams) : Async<unit> = ignoreNotification
    member this.NotebookDocumentDidSave(_arg1: DidSaveNotebookDocumentParams) : Async<unit> = ignoreNotification
    member this.Progress(_arg1: ProgressParams) : Async<unit> = ignoreNotification
    member this.SetTrace(_arg1: SetTraceParams) : Async<unit> = ignoreNotification


module AdaptiveFSharpLspServer =

  open StreamJsonRpc

  let createRpc (handler: IJsonRpcMessageHandler) : JsonRpc =
    let rec (|HandleableException|_|) (e: exn) =
      match e with
      | :? LocalRpcException -> Some()
      | :? TaskCanceledException -> Some()
      | :? OperationCanceledException -> Some()
      | :? Newtonsoft.Json.JsonSerializationException -> Some()
      | :? System.AggregateException as aex ->
        if aex.InnerExceptions.Count = 1 then
          (|HandleableException|_|) aex.InnerException
        else
          None
      | _ -> None

    let (|Flatten|_|) (e: exn) =
      match e with
      | :? AggregateException as aex ->
        let aex = aex.Flatten()

        if aex.InnerExceptions.Count = 1 then
          Some aex.InnerException
        else
          Some e
      | _ -> Some e

    let strategy = StreamJsonRpcTracingStrategy(Tracing.fsacActivitySource)

    { new JsonRpc(handler, ActivityTracingStrategy = strategy) with
        member this.IsFatalException(ex: Exception) =
          match ex with
          | HandleableException -> false
          | _ -> true

        member this.CreateErrorDetails(request: Protocol.JsonRpcRequest, ex: Exception) =
          let isSerializable = this.ExceptionStrategy = ExceptionProcessing.ISerializable

          match ex with
          | Flatten(:? Newtonsoft.Json.JsonSerializationException as ex) ->

            let data: obj = if isSerializable then ex else Protocol.CommonErrorData(ex)

            Protocol.JsonRpcError.ErrorDetail(
              Code = Protocol.JsonRpcErrorCode.ParseError,
              Message = ex.Message,
              Data = data
            )
          | _ -> base.CreateErrorDetails(request, ex)

    }



  let startCore toolsPath workspaceLoaderFactory sourceTextFactory useTransparentCompiler =
    use input = Console.OpenStandardInput()
    use output = Console.OpenStandardOutput()

    // Attempt to prevent any console output from interfering with the LSP communication from libraries that may use Console.WriteLine
    // https://github.com/ionide/ionide-vscode-fsharp/issues/2102
    // This is a best-effort mitigation; libraries that write directly to the underlying stream like (Console.OpenStandardOutput) may still interfere.
    Console.SetOut(TextWriter.Null)

    let requestsHandlings =
      (defaultRequestHandlings (): Map<string, ServerRequestHandling<IFSharpLspServer>>)
      |> Map.add "fsharp/signature" (serverRequestHandling (fun s p -> s.FSharpSignature(p)))
      |> Map.add "fsharp/signatureData" (serverRequestHandling (fun s p -> s.FSharpSignatureData(p)))
      |> Map.add "fsharp/documentationGenerator" (serverRequestHandling (fun s p -> s.FSharpDocumentationGenerator(p)))
      |> Map.add "fsharp/lineLens" (serverRequestHandling (fun s p -> s.FSharpLineLens(p)))
      |> Map.add "fsharp/workspaceLoad" (serverRequestHandling (fun s p -> s.FSharpWorkspaceLoad(p)))
      |> Map.add "fsharp/workspacePeek" (serverRequestHandling (fun s p -> s.FSharpWorkspacePeek(p)))
      |> Map.add "fsharp/project" (serverRequestHandling (fun s p -> s.FSharpProject(p)))
      |> Map.add "fsharp/fsdn" (serverRequestHandling (fun s p -> s.FSharpFsdn(p)))
      |> Map.add "fsharp/dotnetnewlist" (serverRequestHandling (fun s p -> s.FSharpDotnetNewList(p)))
      |> Map.add "fsharp/dotnetnewrun" (serverRequestHandling (fun s p -> s.FSharpDotnetNewRun(p)))
      |> Map.add "fsharp/dotnetaddproject" (serverRequestHandling (fun s p -> s.FSharpDotnetAddProject(p)))
      |> Map.add "fsharp/dotnetremoveproject" (serverRequestHandling (fun s p -> s.FSharpDotnetRemoveProject(p)))
      |> Map.add "fsharp/dotnetaddsln" (serverRequestHandling (fun s p -> s.FSharpDotnetSlnAdd(p)))
      |> Map.add "fsharp/f1Help" (serverRequestHandling (fun s p -> s.FSharpHelp(p)))
      |> Map.add "fsharp/documentation" (serverRequestHandling (fun s p -> s.FSharpDocumentation(p)))
      |> Map.add "fsharp/documentationSymbol" (serverRequestHandling (fun s p -> s.FSharpDocumentationSymbol(p)))
      |> Map.add "fsharp/loadAnalyzers" (serverRequestHandling (fun s p -> s.LoadAnalyzers(p)))
      // |> Map.add "fsharp/fsharpLiterate" (serverRequestHandling (fun s p -> s.FSharpLiterate(p) ))
      |> Map.add "fsharp/pipelineHint" (serverRequestHandling (fun s p -> s.FSharpPipelineHints(p)))
      |> Map.add "fsproj/moveFileUp" (serverRequestHandling (fun s p -> s.FsProjMoveFileUp(p)))
      |> Map.add "fsproj/moveFileDown" (serverRequestHandling (fun s p -> s.FsProjMoveFileDown(p)))
      |> Map.add "fsproj/addFileAbove" (serverRequestHandling (fun s p -> s.FsProjAddFileAbove(p)))
      |> Map.add "fsproj/addFileBelow" (serverRequestHandling (fun s p -> s.FsProjAddFileBelow(p)))
      |> Map.add "fsproj/addFile" (serverRequestHandling (fun s p -> s.FsProjAddFile(p)))
      |> Map.add "fsproj/addExistingFile" (serverRequestHandling (fun s p -> s.FsProjAddExistingFile(p)))
      |> Map.add "fsproj/renameFile" (serverRequestHandling (fun s p -> s.FsProjRenameFile(p)))
      |> Map.add "fsproj/removeFile" (serverRequestHandling (fun s p -> s.FsProjRemoveFile(p)))
      |> Map.add "test/discoverTests" (serverRequestHandling (fun s _ -> s.TestDiscoverTests()))
      |> Map.add "test/runTests" (serverRequestHandling (fun s p -> s.TestRunTests(p)))

    let adaptiveServer lspClient =
      let loader = workspaceLoaderFactory toolsPath
      new AdaptiveFSharpLspServer(loader, lspClient, sourceTextFactory, useTransparentCompiler) :> IFSharpLspServer

    Ionide.LanguageServerProtocol.Server.start
      requestsHandlings
      input
      output
      (fun x -> new FSharpLspClient(x))
      adaptiveServer
      createRpc

  let start (startCore: unit -> LspCloseReason) =
    let logger = LogProvider.getLoggerByName "Startup"

    try
      let result = startCore ()

      logger.info (
        Log.setMessage "Start - Ending LSP mode with {reason}"
        >> Log.addContextDestructured "reason" result
      )

      int result
    with ex ->
      logger.error (Log.setMessage "Start - LSP mode crashed" >> Log.addExn ex)

      3
