namespace FsAutoComplete.Lsp

open System
open System.IO
open System.Threading
open System.Collections.Generic
open FsAutoComplete
open FsAutoComplete.CodeFix
open FsAutoComplete.Logging
open Ionide.LanguageServerProtocol
open Ionide.LanguageServerProtocol.Types
open Ionide.ProjInfo.ProjectSystem
open System.Reactive

open FsAutoComplete.Adaptive
open FsAutoComplete.LspHelpers

open FSharp.Control.Reactive
open FsToolkit.ErrorHandling
open FsAutoComplete.Telemetry
open FsAutoComplete.Utils.Tracing
open FSharp.UMX

open FSharp.Compiler.Text
open CliWrap
open FSharp.Compiler.EditorServices

open FSharp.Data.Adaptive
open Ionide.ProjInfo
open FSharp.Compiler.CodeAnalysis
open FsAutoComplete.UnionPatternMatchCaseGenerator
open System.Collections.Concurrent
open System.Text.RegularExpressions
open IcedTasks
open System.Threading.Tasks
open FsAutoComplete.FCSPatches
open FsAutoComplete.Lsp
open FsAutoComplete.Lsp.Helpers
open FSharp.Compiler.Syntax
open FsAutoComplete.ProjectWorkspace
open FSharp.Analyzers.SDK
open Serilog.Extensions.Logging

/// <summary>Handle tracking in-flight ServerProgressReport and allow cancellation of actions if a client decides to.</summary>
type ServerProgressLookup() =
  // This is a dictionary of all the progress reports that are currently active
  // Use a WeakReference to avoid memory leaks
  let progressTable = Dictionary<ProgressToken, WeakReference<ServerProgressReport>>()

  // Although it's small data, we don't want to keep it around forever
  let timer =
    new Timers.Timer((TimeSpan.FromMinutes 1.).TotalMilliseconds, AutoReset = true)

  let timerSub =
    timer.Elapsed.Subscribe(fun _ ->
      lock progressTable (fun () ->
        let derefs =
          progressTable
          |> Seq.filter (fun (KeyValue(_, reporters)) ->
            match reporters.TryGetTarget() with
            | (true, _) -> false
            | _ -> true)
          |> Seq.toList

        for (KeyValue(tokens, _)) in derefs do
          progressTable.Remove(tokens) |> ignore<bool>))


  /// <summary>Creates a ServerProgressReport and keeps track of it.</summary>
  /// <param name="lspClient">The FSharpLspClient to communicate to the client with.</param>
  /// <param name="token">Optional token. It will be generated otherwise.</param>
  /// <param name="cancellable">Informs that the ServerProgressReport is cancellable to the client.</param>
  /// <returns></returns>
  member x.CreateProgressReport(lspClient: FSharpLspClient, ?token: ProgressToken, ?cancellable: bool) =
    let progress =
      new ServerProgressReport(lspClient, ?token = token, ?cancellableDefault = cancellable)

    lock progressTable (fun () ->
      progressTable.Add(progress.ProgressToken, new WeakReference<ServerProgressReport>(progress)))

    progress


  /// <summary>Signal a ServerProgressReport to Cancel it's CancellationTokenSource.</summary>
  /// <param name="token">The ProgressToken used to identify the ServerProgressReport</param>
  ///
  /// <remarks>
  /// See <see href="https://microsoft.github.io/language-server-protocol/specifications/lsp/3.17/specification/#window_workDoneProgress_cancel">LSP Spec on WorkDoneProgress Cancel</see> for more information.
  /// </remarks>
  member x.Cancel(token: ProgressToken) =
    let progress =
      lock progressTable (fun () ->
        match progressTable.TryGetValue(token) with
        | true, weakRef ->
          progressTable.Remove(token) |> ignore<bool>

          match weakRef.TryGetTarget() with
          | true, progress -> Some progress
          | _ -> None
        | _ -> None)

    // Cancel outside the lock: the token callbacks may take other locks.
    progress |> Option.iter (fun p -> p.Cancel())

  interface IDisposable with
    member x.Dispose() =
      timerSub.Dispose()
      timer.Dispose()

[<RequireQualifiedAccess>]
type WorkspaceChosen =
  | Projs of HashSet<string<LocalPath>>
  | NotChosen

[<RequireQualifiedAccess>]
type AdaptiveWorkspaceChosen =
  | Projs of amap<string<LocalPath>, DateTime>
  | NotChosen





[<CustomEquality; NoComparison>]
type LoadedProject =
  {
    ProjectOptions: Types.ProjectOptions
    FSharpProjectCompilerOptions: aval<CompilerProjectOption>
    LanguageVersion: LanguageVersionShim
  }

  interface IEquatable<LoadedProject> with
    member x.Equals(other) = x.ProjectOptions = other.ProjectOptions

  override x.GetHashCode() = x.ProjectOptions.GetHashCode()

  override x.Equals(other: obj) =
    match other with
    | :? LoadedProject as other -> (x :> IEquatable<_>).Equals other
    | _ -> false

  member x.SourceFilesTagged =
    x.ProjectOptions.SourceFiles |> List.map Utils.normalizePath |> List.toArray

  member x.ProjectFileName = x.ProjectOptions.ProjectFileName

module internal SourceFileIndex =
  // Hashing a project walks its MSBuild metadata. Reuse the hash for every
  // source file until the project options change.
  [<Sealed>]
  type private Entry(project: LoadedProject) =
    let hash = project.GetHashCode()
    member _.Project = project
    override _.GetHashCode() = hash

    interface IEquatable<Entry> with
      member this.Equals(other) =
        obj.ReferenceEquals(this, other)
        || (not (isNull (box other)) && project = other.Project)

    override this.Equals(other: obj) =
      match other with
      | :? Entry as entry -> (this :> IEquatable<Entry>).Equals entry
      | _ -> false

  let create (projects: amap<string<LocalPath>, LoadedProject>) =
    projects
    |> AMap.map' Entry
    |> AMap.toASet
    |> ASet.collect (fun (_, entry) ->
      entry.Project.SourceFilesTagged
      |> ASet.ofArray
      |> ASet.map (fun file -> file, entry))
    |> AMap.ofASet
    |> AMap.map' (HashSet.toList >> List.map _.Project)

/// The reality is a file can be in multiple projects
/// This is extracted to make it easier to do some type of customized select in the future
type IFindProject =
  abstract member FindProject:
    sourceFile: string<LocalPath> * projects: LoadedProject seq -> Result<LoadedProject, string>

type FindFirstProject() =
  interface IFindProject with
    member x.FindProject(sourceFile, projects) =
      projects
      |> Seq.sortBy (fun p -> p.ProjectFileName)
      |> Seq.tryFind (fun p -> p.SourceFilesTagged |> Array.exists (fun f -> f = sourceFile))
      |> Result.ofOption (fun () ->
        let allProjects =
          String.join ", " (projects |> Seq.map (fun p -> p.ProjectFileName))

        $"Couldn't find a corresponding project for {sourceFile}. \n Projects include {allProjects}. \nHave the projects loaded yet or have you tried restoring your project/solution?")

module TestProjectHelpers =
  /// A project whose tests one of the configured platforms can discover and run.
  let isRunnableTestProject (mtpEnabled: bool) (project: Types.ProjectOptions) =
    TestServer.TestProject.getNewestRunnablePlatform mtpEnabled project
    |> Option.isSome

/// The FCS file system is process-wide. Every AdaptiveState adds the files it has open to it, newest state first,
/// and removes them again when it is disposed, so a disposed state is neither kept alive nor read from.
module SharedFileSystem =
  let private gate = obj ()

  let mutable private openFileLookups: (string<LocalPath> -> VolatileFile option) list =
    []

  let mutable private installed = false

  let private tryFindOpenFile file = openFileLookups |> List.tryPick (fun tryFind -> tryFind file)

  let register (lookup: string<LocalPath> -> VolatileFile option) : IDisposable =
    lock gate (fun () ->
      if not installed then
        FSharp.Compiler.IO.FileSystemAutoOpens.FileSystem <-
          FileSystem(FSharp.Compiler.IO.FileSystemAutoOpens.FileSystem, tryFindOpenFile)

        installed <- true

      openFileLookups <- lookup :: openFileLookups)

    { new IDisposable with
        member _.Dispose() =
          lock gate (fun () ->
            openFileLookups <-
              openFileLookups
              |> List.filter (fun tryFind -> not (obj.ReferenceEquals(tryFind, lookup))))
    }

type FileHasBeenChecked =
  {
    Options: LoadedProject
    CompilerOptions: CompilerProjectOption
    ParseAndCheckResults: ParseAndCheckResults
    VolatileFile: VolatileFile
    CancellationToken: CancellationToken
  }


/// What a test run hands VSTest, settled before anything is launched.
[<RequireQualifiedAccess>]
type VsTestRun =
  /// Every test in the sources, or those the VSTest filter expression selects.
  | Sources of sources: string list * testCaseFilter: string option
  /// The cases the ids name, as (source, test case id, id). VSTest runs a case only from the
  /// object its discovery returned, so these are discovered again before they are run.
  | Cases of (string * Guid * TestServer.ParsedTestId) list

type AdaptiveState
  (
    lspClient: FSharpLspClient,
    sourceTextFactory: ISourceTextFactory,
    workspaceLoader: IWorkspaceLoader,
    useTransparentCompiler: bool
  ) =
  let logger = LogProvider.getLoggerFor<AdaptiveState>()
  let thisType = typeof<AdaptiveState>
  let disposables = new Disposables.CompositeDisposable()
  let progressLookup = new ServerProgressLookup()
  do disposables.Add progressLookup

  let config = cval<FSharpConfig> FSharpConfig.Default

  let typecheckProgressReporter =
    new SharedProgressReporter(
      "Typechecking",
      (fun () -> progressLookup.CreateProgressReport(lspClient, cancellable = true))
    )

  do disposables.Add typecheckProgressReporter

  let analyzerProgressReporter =
    new SharedProgressReporter(
      "Analyzing",
      (fun () -> progressLookup.CreateProgressReport(lspClient, cancellable = true)),
      isEnabled = (fun () -> (AVal.force config).Notifications.BackgroundServiceProgress)
    )

  do disposables.Add analyzerProgressReporter

  let serilogLoggerFactory = new SerilogLoggerFactory(Serilog.Log.Logger)
  do disposables.Add serilogLoggerFactory

  let projectSelector = cval<IFindProject>(FindFirstProject())

  let rootPath = cval<string option> None

  let checker =
    config
    |> AVal.map (fun c ->
      c.EnableAnalyzers, c.Fsac.CachedTypeCheckCount, c.Fsac.ParallelReferenceResolution, useTransparentCompiler)
    |> AVal.map (FSharpCompilerServiceChecker)

  let configChanges =
    aval {
      let! config = config
      and! checker = checker
      and! rootPath = rootPath

      return config, checker, rootPath
    }




  let mutable traceNotifications: ProgressListener option = None

  /// <summary>Toggles trace notifications on or off.</summary>
  /// <param name="shouldTrace">Determines if tracing should occur</param>
  /// <param name="traceNamespaces">The namespaces to start tracing</param>
  /// <returns></returns>
  let toggleTraceNotification shouldTrace traceNamespaces =
    traceNotifications |> Option.iter dispose

    if shouldTrace then
      traceNotifications <- Some(new ProgressListener(lspClient, traceNamespaces))
    else
      traceNotifications <- None

  /// <summary>Sets tje FSI arguments on the FSharpCompilerServiceChecker</summary>
  /// <param name="checker"></param>
  /// <param name="fsiCompilerToolLocations">Compiler tool locations</param>
  /// <param name="fsiExtraParameters">Any extra parameters to pass to FSI</param>
  let setFSIArgs
    (checker: FSharpCompilerServiceChecker)
    (fsiCompilerToolLocations: string array)
    (fsiExtraParameters: seq<string>)
    =
    let toCompilerToolArgument (path: string) = sprintf "--compilertool:%s" path

    checker.SetFSIAdditionalArguments
      [|
        yield! fsiCompilerToolLocations |> Array.map toCompilerToolArgument
        yield! fsiExtraParameters
      |]


  let analyzersClient =
    FSharp.Analyzers.SDK.Client<FSharp.Analyzers.SDK.EditorAnalyzerAttribute, FSharp.Analyzers.SDK.EditorContext>(
      serilogLoggerFactory.CreateLogger "FSharp.Analyzers.SDK"
    )

  /// <summary>Loads F# Analyzers from the configured directories</summary>
  let loadAnalyzers

    (enableAnalyzers: bool)
    (includeAnalyzers: string array)
    (excludeAnalyzers: string array)
    (analyzerPaths: string array)
    (options: LoadedProject list)
    =


    if enableAnalyzers then
      let mutable assemblyLoadStats =
        {
          AnalyzerAssemblies = 0
          AnalyzerNames = []
          FailedAssemblies = 0
        }

      let excludeInclude =
        match excludeAnalyzers, includeAnalyzers with
        | e, [||] -> FSharp.Analyzers.SDK.ExcludeInclude.ExcludeFilter(fun (s: string) -> Array.contains s e)
        | [||], i -> FSharp.Analyzers.SDK.ExcludeInclude.IncludeFilter(fun (s: string) -> Array.contains s i)
        | _e, i ->
          Loggers.analyzers.warn (
            Log.setMessage
              "--exclude-analyzers and --include-analyzers are mutually exclusive, ignoring --exclude-analyzers"
          )

          FSharp.Analyzers.SDK.ExcludeInclude.IncludeFilter(fun (s: string) -> Array.contains s i)

      for opt in options do
        for analyzer in opt.ProjectOptions.Analyzers do

          Loggers.analyzers.info (
            Log.setMessageI $"Loading analyzer {analyzer:dir} from {opt.ProjectFileName:projectName}"
          )

          let stats = analyzersClient.LoadAnalyzers(analyzer.DllRootPath)

          assemblyLoadStats <-
            {
              AnalyzerAssemblies = assemblyLoadStats.AnalyzerAssemblies + stats.AnalyzerAssemblies
              AnalyzerNames = assemblyLoadStats.AnalyzerNames @ stats.AnalyzerNames
              FailedAssemblies = assemblyLoadStats.FailedAssemblies + stats.FailedAssemblies
            }


      analyzerPaths
      |> Array.iter (fun analyzerPath ->
        Loggers.analyzers.info (Log.setMessageI $"Loading analyzers from {analyzerPath:dir}")
        let stats = analyzersClient.LoadAnalyzers(analyzerPath, excludeInclude)

        assemblyLoadStats <-
          {
            AnalyzerAssemblies = assemblyLoadStats.AnalyzerAssemblies + stats.AnalyzerAssemblies
            AnalyzerNames = assemblyLoadStats.AnalyzerNames @ stats.AnalyzerNames
            FailedAssemblies = assemblyLoadStats.FailedAssemblies + stats.FailedAssemblies
          }

      )

      Loggers.analyzers.info (
        Log.setMessageI
          $"{assemblyLoadStats.AnalyzerAssemblies:dllNo} dlls including {assemblyLoadStats.Analyzers:analyzersNo} analyzers with {assemblyLoadStats.FailedAssemblies:failedAssemblies} failed assemblies"
      )
    else
      Loggers.analyzers.info (Log.setMessage "Analyzers disabled")


  /// <summary></summary>
  /// <param name="checker">the FSharpCompilerServiceChecker</param>
  /// <param name="dotnetRoot">The path to dotnet</param>
  /// <param name="rootPath">The root path</param>
  /// <returns></returns>
  let setDotnetRoot (checker: FSharpCompilerServiceChecker) (dotnetRoot: string) (rootPath: string option) =
    let di = DirectoryInfo dotnetRoot

    if di.Exists then
      let dotnetBinary =
        if
          System.Runtime.InteropServices.RuntimeInformation.IsOSPlatform(Runtime.InteropServices.OSPlatform.Windows)
        then
          FileInfo(Path.Combine(di.FullName, "dotnet.exe"))
        else
          FileInfo(Path.Combine(di.FullName, "dotnet"))

      if dotnetBinary.Exists then
        checker.SetDotnetRoot(dotnetBinary, defaultArg rootPath System.Environment.CurrentDirectory |> DirectoryInfo)

    else
      // if we were mistakenly given the path to a dotnet binary
      // then use the parent directory as the dotnet root instead
      let fi = FileInfo(di.FullName)

      if fi.Exists && (fi.Name = "dotnet" || fi.Name = "dotnet.exe") then
        checker.SetDotnetRoot(fi, defaultArg rootPath System.Environment.CurrentDirectory |> DirectoryInfo)



  // Syncs config changes to the mutable world
  do
    AVal.Observable.onValueChangedWeak configChanges
    |> Observable.subscribe (fun (config, checker, rootPath) ->
      toggleTraceNotification config.Notifications.Trace config.Notifications.TraceNamespaces

      setFSIArgs checker config.FSICompilerToolLocations config.FSIExtraSharedParameters



      setDotnetRoot checker config.DotNetRoot rootPath)
    |> disposables.Add



  let tfmConfig =
    config
    |> AVal.map (fun c ->
      if c.UseSdkScripts then
        FSIRefs.TFM.NetCore
      else
        FSIRefs.TFM.NetFx)


  let sendDiagnostics (uri: DocumentUri) (version: int option) (diags: Diagnostic[]) =
    logger.info (Log.setMessageI $"SendDiag for {uri:file}: {diags.Length:diags} entries")

    {
      Uri = uri
      Diagnostics = diags
      Version = version
    }
    |> lspClient.TextDocumentPublishDiagnostics


  let diagnosticCollections = new DiagnosticCollection(sendDiagnostics)
  do disposables.Add diagnosticCollections

  let notifications =
    Event<NotificationEvent * CancellationToken * TaskCompletionSource<unit> option>()

  let triggerNotification notification ct = notifications.Trigger(notification, ct, None)

  let triggerNotificationAndWait =
    AcknowledgedNotification.triggerAndWait notifications

  do
    workspaceLoader.Notifications.Subscribe(fun n ->
      let inline trigger n = triggerNotification n CancellationToken.None

      match n with
      | Ionide.ProjInfo.Types.WorkspaceProjectState.Loading(p) -> ProjectResponse.ProjectLoading(p)
      | Ionide.ProjInfo.Types.WorkspaceProjectState.Loaded(p, _knownProjs, cache) ->

        let projViewerItemsNormalized = ProjectViewer.render p

        let responseFiles =
          projViewerItemsNormalized.Items
          |> List.map (function
            | ProjectViewerItem.Compile(p, c) -> ProjectViewerItem.Compile(Helpers.fullPathNormalized p, c))
          |> List.choose (function
            | ProjectViewerItem.Compile(p, _) -> Some p)

        let references = FscArguments.references (p.OtherOptions)

        let ws =
          {
            ProjectFileName = p.ProjectFileName
            ProjectFiles = responseFiles
            OutFileOpt = Option.ofObj p.TargetPath
            References = references
            Extra = p
            ProjectItems = projViewerItemsNormalized.Items
            Additionals = Map.empty
          }

        ProjectResponse.Project(ws, cache)

      | Ionide.ProjInfo.Types.WorkspaceProjectState.Failed(p, e) -> ProjectResponse.ProjectError(p, e)
      |> NotificationEvent.Workspace
      |> trigger

    )
    |> disposables.Add

  let scriptFileProjectOptions = Event<CompilerProjectOption>()

  let fileParsed =
    Event<FSharpParseFileResults * CompilerProjectOption * CancellationToken>()

  let fileChecked = Event<FileHasBeenChecked>()

  /// Gets the function that finds the tests of the test framework that the project references.
  /// Returns None when the project references none of the supported test frameworks, so it has no tests.
  let tryGetTestDetector (proj: CompilerProjectOption) =
    let references (assembly: string) = proj.OtherOptions |> List.exists (fun o -> o.Contains assembly)

    if references "Expecto.dll" then
      Some TestAdapter.getExpectoTests
    elif references "nunit.framework.dll" then
      Some TestAdapter.getNUnitTest
    elif references "xunit.assert.dll" || references "xunit.v3.assert.dll" then
      Some TestAdapter.getXUnitTest
    else
      None

  let detectTests (parseResults: FSharpParseFileResults) (proj: CompilerProjectOption) ct =
    try
      logger.info (Log.setMessageI $"Test Detection of {parseResults.FileName:file} started")

      let fn = Utils.normalizePath parseResults.FileName


      let res =
        match tryGetTestDetector proj with
        | Some getTests -> getTests parseResults.ParseTree
        | None -> []

      logger.info (Log.setMessageI $"Test Detection of {parseResults.FileName:file} - {res:res}")

      triggerNotification (NotificationEvent.TestDetected(fn, res |> List.toArray)) ct
    with e ->
      logger.info (
        Log.setMessageI $"Test Detection of {parseResults.FileName:file} failed"
        >> Log.addExn e
      )

  do
    disposables.Add
    <| fileParsed.Publish.Subscribe(fun (parseResults, proj, ct) -> detectTests parseResults proj ct)

  let analyzersLocker = new SemaphoreSlim(1, 1)

  let typecheckLocker =
    let maxConcurrency =
      Math.Max(1.0, Math.Floor(float System.Environment.ProcessorCount * 0.75)) |> int

    new SemaphoreSlim(maxConcurrency, maxConcurrency)

  // The names the analyzers publish their diagnostics under.
  let unusedOpensKind = "F# Unused opens"
  let unusedDeclarationsKind = "F# Unused declarations"
  let simplifyNamesKind = "F# simplify names"
  let unnecessaryParenthesesKind = "F# unnecessary parentheses"
  let externalAnalyzersKind = "F# Analyzers"

  let analysisBatches = AnalysisBatches()

  // The external analyzers run outside analyzersLocker, and publish or clear behind this lock.
  let externalAnalyzersPublishLocker = new SemaphoreSlim(1, 1)

  /// `isSuperseded` tells whether a later analysis batch replaced this one.
  let builtInCompilerAnalyzers config (isSuperseded: unit -> bool) (file: VolatileFile) (tyRes: ParseAndCheckResults) =
    let filePath = file.FileName

    // Checked while holding analyzersLocker: an analyzer of this batch publishes before it lets go of the lock, so a
    // later batch, which clears behind the same lock, always comes after it.
    let throwIfSuperseded () =
      if isSuperseded () then
        raise (OperationCanceledException())

    let filePathUntag = UMX.untag filePath
    let source = file.Source
    let fileName = Path.GetFileName filePathUntag


    let inline getSourceLine lineNo = (source: ISourceText).GetLineString(lineNo - 1)

    let checkUnusedOpens (batch: SharedProgressBatch) =
      asyncEx {
        try
          let! ct = Async.CancellationToken
          use _operation = batch.Begin()
          use! _l = analyzersLocker.LockAsync(ct)
          batch.CancellationToken.ThrowIfCancellationRequested()
          throwIfSuperseded ()
          use _running = analyzerProgressReporter.Begin($"Unused opens - {fileName}")

          let! unused =
            UnusedOpens.getUnusedOpens (tyRes.GetCheckResults, getSourceLine)
            |> Async.withCancellation batch.CancellationToken

          do!
            triggerNotificationAndWait
              (NotificationEvent.UnusedOpens(filePath, (unused |> List.toArray), file.Version))
              ct
        with
        | :? OperationCanceledException -> logger.debug (Log.setMessage "checkUnusedOpens cancelled")
        | e -> logger.error (Log.setMessage "checkUnusedOpens failed" >> Log.addExn e)
      }

    let checkUnusedDeclarations (batch: SharedProgressBatch) =
      asyncEx {
        try
          let! ct = Async.CancellationToken
          use _operation = batch.Begin()
          use! _l = analyzersLocker.LockAsync(ct)
          batch.CancellationToken.ThrowIfCancellationRequested()
          throwIfSuperseded ()
          use _running = analyzerProgressReporter.Begin($"Unused declarations - {fileName}")

          let isScript = Utils.isAScript (filePathUntag)

          let! unused =
            UnusedDeclarations.getUnusedDeclarations (tyRes.GetCheckResults, isScript)
            |> Async.withCancellation batch.CancellationToken

          let unused = unused |> Seq.toArray

          do! triggerNotificationAndWait (NotificationEvent.UnusedDeclarations(filePath, unused, file.Version)) ct
        with
        | :? OperationCanceledException -> logger.debug (Log.setMessage "checkUnusedDeclarations cancelled")
        | e -> logger.error (Log.setMessage "checkUnusedDeclarations failed" >> Log.addExn e)
      }

    let checkSimplifiedNames (batch: SharedProgressBatch) =
      asyncEx {
        try
          let! ct = Async.CancellationToken
          use _operation = batch.Begin()
          use! _l = analyzersLocker.LockAsync(ct)
          batch.CancellationToken.ThrowIfCancellationRequested()
          throwIfSuperseded ()
          use _running = analyzerProgressReporter.Begin($"Simplify names - {fileName}")

          let! simplified =
            SimplifyNames.getSimplifiableNames (tyRes.GetCheckResults, getSourceLine)
            |> Async.withCancellation batch.CancellationToken

          let simplified = Array.ofSeq simplified
          do! triggerNotificationAndWait (NotificationEvent.SimplifyNames(filePath, simplified, file.Version)) ct
        with
        | :? OperationCanceledException -> logger.debug (Log.setMessage "checkSimplifiedNames cancelled")
        | e -> logger.error (Log.setMessage "checkSimplifiedNames failed" >> Log.addExn e)
      }

    let checkUnnecessaryParentheses (batch: SharedProgressBatch) =
      asyncEx {
        try
          let! ct = Async.CancellationToken
          use _operation = batch.Begin()
          use! _l = analyzersLocker.LockAsync(ct)
          batch.CancellationToken.ThrowIfCancellationRequested()
          throwIfSuperseded ()
          use _running = analyzerProgressReporter.Begin($"Unnecessary parens - {fileName}")

          let unnecessaryParentheses =
            (System.Collections.Generic.HashSet(comparer = Range.comparer), tyRes.GetAST)
            ||> ParsedInput.fold (fun ranges path node ->
              batch.CancellationToken.ThrowIfCancellationRequested()

              match node with
              | SyntaxNode.SynExpr(SynExpr.Paren(expr = inner; rightParenRange = Some _; range = range)) when
                not (SynExpr.shouldBeParenthesizedInContext getSourceLine path inner)
                ->
                ignore (ranges.Add range)
                ranges

              | SyntaxNode.SynPat(SynPat.Paren(inner, range)) when
                not (SynPat.shouldBeParenthesizedInContext path inner)
                ->
                ignore (ranges.Add range)
                ranges

              | _ -> ranges)

          batch.CancellationToken.ThrowIfCancellationRequested()

          do!
            triggerNotificationAndWait
              (NotificationEvent.UnnecessaryParentheses(filePath, Array.ofSeq unnecessaryParentheses, file.Version))
              ct
        with
        | :? OperationCanceledException -> logger.debug (Log.setMessage "checkUnnecessaryParentheses cancelled")
        | e -> logger.error (Log.setMessage "checkUnnecessaryParentheses failed" >> Log.addExn e)
      }

    let inline isNotExcluded (exclusions: Regex array) =
      exclusions |> Array.exists (fun r -> r.IsMatch filePathUntag) |> not

    // Whether each analyzer applies to the file, the name it publishes under, and the analyzer.
    let analyzers =
      [
        // if config.Linter then
        //   commands.Lint filePath |> Async .Ignore
        config.UnusedOpensAnalyzer && isNotExcluded config.UnusedOpensAnalyzerExclusions,
        unusedOpensKind,
        checkUnusedOpens

        config.UnusedDeclarationsAnalyzer
        && isNotExcluded config.UnusedDeclarationsAnalyzerExclusions,
        unusedDeclarationsKind,
        checkUnusedDeclarations

        config.SimplifyNameAnalyzer
        && isNotExcluded config.SimplifyNameAnalyzerExclusions,
        simplifyNamesKind,
        checkSimplifiedNames

        config.UnnecessaryParenthesesAnalyzer
        && isNotExcluded config.UnnecessaryParenthesesAnalyzerExclusions,
        unnecessaryParenthesesKind,
        checkUnnecessaryParentheses
      ]

    // No analyzer runs for an empty file.
    let running, idle =
      analyzers
      |> List.partition (fun (applies, _, _) -> applies && source.Length > 0)

    async {
      // An analyzer that does not run for this version (turned off, the file excluded or empty) may have reported for
      // an earlier one, and nothing else would take that back.
      let uri = Path.LocalPathToUri filePath

      // Behind analyzersLocker once for all the clears: the file waits its turn behind the analyzers of other files
      // one time, not once for each clear.
      if not idle.IsEmpty then
        try
          do!
            asyncEx {
              let! ct = Async.CancellationToken
              use! _l = analyzersLocker.LockAsync(ct)
              throwIfSuperseded ()

              do!
                idle
                |> List.map (fun (_, kind, _) -> kind, diagnosticCollections.ClearForAndWait(uri, kind, file.Version))
                // One failure must not stop the other clears, the analyzers or fsharp/documentAnalyzed.
                |> AnalyzerClears.runEach (fun kind e ->
                  match e with
                  | :? OperationCanceledException ->
                    logger.debug (Log.setMessage "Clearing {kind} cancelled" >> Log.addContext "kind" kind)
                  | e ->
                    logger.error (
                      Log.setMessage "Clearing {kind} failed"
                      >> Log.addContext "kind" kind
                      >> Log.addExn e
                    ))
            }
        with
        | :? OperationCanceledException -> logger.debug (Log.setMessage "Clearing the idle analyzers cancelled")
        | e -> logger.error (Log.setMessage "Clearing the idle analyzers failed" >> Log.addExn e)

      let analyzers = running |> List.map (fun (_, _, check) -> check)

      // The analyzers run one at a time behind analyzersLocker. One batch keeps them in one progress report,
      // and a cancel of that report stops the analyzers that did not run yet.
      use batch = analyzerProgressReporter.BeginBatch(analyzers.Length)

      do!
        analyzers
        |> List.map (fun check -> check batch)
        |> Async.parallel75
        |> Async.Ignore<unit[]>
    }

  let tryUriCreate (s: string) =
    match Uri.TryCreate(s, UriKind.Absolute) with
    | true, uri -> ValueSome uri
    | _ -> ValueNone

  let runAnalyzers
    (isSuperseded: unit -> bool)
    (config: FSharpConfig)
    (analyzerPaths: string array)
    (parseAndCheck: ParseAndCheckResults)
    (volatileFile: VolatileFile)
    (options: LoadedProject)
    (compilerOptions: CompilerProjectOption)
    =
    asyncEx {
      if config.EnableAnalyzers then
        let file = volatileFile.FileName

        try
          let fileName = Path.GetFileName(UMX.untag file)
          use progress = analyzerProgressReporter.Begin($"External analyzers - {fileName}")

          Loggers.analyzers.info (
            Log.setMessage "begin analysis of {file}"
            >> Log.addContextDestructured "file" file
          )

          let analyzerOptions =
            match compilerOptions with
            | CompilerProjectOption.BackgroundCompiler po -> AnalyzerProjectOptions.BackgroundCompilerOptions po
            | CompilerProjectOption.TransparentCompiler po -> AnalyzerProjectOptions.TransparentCompilerOptions po

          match parseAndCheck.GetCheckResults.ImplementationFile with
          | Some tast ->
            let analyzerPredicate (analyzer: FSharp.Analyzers.SDK.Client.RegisteredAnalyzer<EditorContext>) =
              let currentAnalyzerDllPath =
                tryUriCreate (IO.Path.GetFullPathSafe analyzer.AssemblyPath)

              let inline inMainAnalyzer () =
                analyzerPaths
                |> Array.exists (fun p ->
                  let baseAnalyzerLoadingPath = tryUriCreate p

                  (baseAnalyzerLoadingPath, currentAnalyzerDllPath)
                  ||> ValueOption.map2 (fun basePath currentPath -> basePath.IsBaseOf currentPath)
                  |> ValueOption.exists id)

              let inline inPackageReference () =
                options.ProjectOptions.Analyzers
                |> List.exists (fun a ->
                  let projectSpecificAnalyzerPath = tryUriCreate a.DllRootPath

                  (projectSpecificAnalyzerPath, currentAnalyzerDllPath)
                  ||> ValueOption.map2 (fun basePath currentPath -> basePath.IsBaseOf currentPath)
                  |> ValueOption.exists id)

              inMainAnalyzer () || inPackageReference ()


            let! res =
              Commands.analyzerHandler (
                analyzersClient,
                file,
                volatileFile.Source,
                parseAndCheck.GetParseResults,
                tast,
                parseAndCheck.GetCheckResults,
                analyzerOptions,
                analyzerPredicate
              )
              |> Async.withCancellation progress.CancellationToken

            let! ct = Async.CancellationToken
            // As the built-in analyzers do behind analyzersLocker: a later batch publishes or clears after this one.
            use! _l = externalAnalyzersPublishLocker.LockAsync(ct)

            if isSuperseded () then
              raise (OperationCanceledException())

            do! triggerNotificationAndWait (NotificationEvent.AnalyzerMessage(res, file, volatileFile.Version)) ct

            Loggers.analyzers.info (Log.setMessageI $"end analysis of {file:file}")

          | _ ->
            Loggers.analyzers.info (Log.setMessageI $"missing components of {file:file} to run analyzers, skipped them")

            ()
        with
        | :? OperationCanceledException -> Loggers.analyzers.debug (Log.setMessageI $"Run cancelled for {file:file}")
        | ex -> Loggers.analyzers.error (Log.setMessageI $"Run failed for {file:file}" >> Log.addExn ex)
    }



  let handleCommandEvents (n: NotificationEvent, ct: CancellationToken, completion: TaskCompletionSource<unit> option) =
    try
      async {

        try
          match n with
          | NotificationEvent.FileParsed fn ->
            let uri = Path.LocalPathToUri fn

            do! ({ Content = UMX.untag uri }: PlainNotification) |> lspClient.NotifyFileParsed
          | NotificationEvent.Workspace ws ->

            let ws =
              match ws with
              | ProjectResponse.Project(x, _) -> CommandResponse.project JsonSerializer.writeJson x
              | ProjectResponse.ProjectError(_, errorDetails) ->
                CommandResponse.projectError JsonSerializer.writeJson errorDetails
              | ProjectResponse.ProjectLoading(projectFileName) ->
                CommandResponse.projectLoading JsonSerializer.writeJson projectFileName
              | ProjectResponse.WorkspaceLoad(finished) ->
                CommandResponse.workspaceLoad JsonSerializer.writeJson finished
              | ProjectResponse.ProjectChanged(_projectFileName) -> failwith "Not Implemented"

            logger.info (Log.setMessage "Workspace Notify {ws}" >> Log.addContextDestructured "ws" ws)
            do! ({ Content = ws }: PlainNotification) |> lspClient.NotifyWorkspace

          | NotificationEvent.ParseError(errors, file, version) ->
            let uri = Path.LocalPathToUri file
            let diags = errors |> Array.map fcsErrorToDiagnostic
            do! diagnosticCollections.SetForAndWait(uri, "F# Compiler", version, diags)

          | NotificationEvent.UnusedOpens(file, opens, version) ->
            let uri = Path.LocalPathToUri file

            let diags =
              opens
              |> Array.map (fun n ->
                {
                  Range = fcsRangeToLsp n
                  Code = Some(U2.C2 "FSAC0001")
                  Severity = Some DiagnosticSeverity.Hint
                  Source = Some "FSAC"
                  Message = "Unused open statement"
                  RelatedInformation = None
                  Tags = Some [| DiagnosticTag.Unnecessary |]
                  Data = None
                  CodeDescription = None
                })

            do! diagnosticCollections.SetForAndWait(uri, unusedOpensKind, version, diags)

          | NotificationEvent.UnusedDeclarations(file, decls, version) ->
            let uri = Path.LocalPathToUri file

            let diags =
              decls
              |> Array.map (fun n ->
                {
                  Range = fcsRangeToLsp n
                  Code = Some(U2.C2 "FSAC0003")
                  Severity = Some DiagnosticSeverity.Hint
                  Source = Some "FSAC"
                  Message = "This value is unused"
                  RelatedInformation = Some [||]
                  Tags = Some [| DiagnosticTag.Unnecessary |]
                  Data = None
                  CodeDescription = None
                })

            do! diagnosticCollections.SetForAndWait(uri, unusedDeclarationsKind, version, diags)

          | NotificationEvent.SimplifyNames(file, decls, version) ->
            let uri = Path.LocalPathToUri file

            let diags =
              decls
              |> Array.map

                  (fun
                       ({
                          Range = range
                          RelativeName = _relName
                        }) ->
                    {
                      Diagnostic.Range = fcsRangeToLsp range
                      Code = Some(U2.C2 "FSAC0002")
                      Severity = Some DiagnosticSeverity.Hint
                      Source = Some "FSAC"
                      Message = "This qualifier is redundant"
                      RelatedInformation = Some [||]
                      Tags = Some [| DiagnosticTag.Unnecessary |]
                      Data = None
                      CodeDescription = None
                    })

            do! diagnosticCollections.SetForAndWait(uri, simplifyNamesKind, version, diags)

          | NotificationEvent.UnnecessaryParentheses(file, ranges, version) ->
            let uri = Path.LocalPathToUri file

            let diags =
              ranges
              |> Array.map (fun range ->
                {
                  Diagnostic.Range = fcsRangeToLsp range
                  Code = Some(U2.C2 "FSAC0004")
                  Severity = Some DiagnosticSeverity.Hint
                  Source = Some "FSAC"
                  Message = "Parentheses can be removed"
                  RelatedInformation = Some [||]
                  Tags = Some [| DiagnosticTag.Unnecessary |]
                  Data = None
                  CodeDescription = None
                })

            do! diagnosticCollections.SetForAndWait(uri, unnecessaryParenthesesKind, version, diags)

          // | NotificationEvent.Lint (file, warnings) ->
          //     let uri = Path.LocalPathToUri file
          //     // let fs =
          //     //     warnings |> List.choose (fun w ->
          //     //         w.Warning.Details.SuggestedFix
          //     //         |> Option.bind (fun f ->
          //     //             let f = f.Force()
          //     //             let range = fcsRangeToLsp w.Warning.Details.Range
          //     //             f |> Option.map (fun f -> range, {Range = range; NewText = f.ToText})
          //     //         )
          //     //     )

          //     let diags =
          //         warnings
          //         |> List.map(fun w ->
          //             let range = fcsRangeToLsp w.Warning.Details.Range
          //             let fixes =
          //               match w.Warning.Details.SuggestedFix with
          //               | None -> None
          //               | Some lazyFix ->
          //                 match lazyFix.Value with
          //                 | None -> None
          //                 | Some fix ->
          //                   Some (box [ { Range = fcsRangeToLsp fix.FromRange; NewText = fix.ToText } ] )
          //             let uri = Option.ofObj w.HelpUrl |> Option.map (fun url -> { Href = Some (Uri url) })
          //             { Range = range
          //               Code = Some w.Code
          //               Severity = Some DiagnosticSeverity.Information
          //               Source = "F# Linter"
          //               Message = w.Warning.Details.Message
          //               RelatedInformation = None
          //               Tags = None
          //               Data = fixes
          //               CodeDescription = uri }
          //         )
          //         |> List.sortBy (fun diag -> diag.Range)
          //         |> List.toArray
          //     diagnosticCollections.SetFor(uri, "F# Linter", diags)

          | NotificationEvent.Canceled(msg) ->
            let ntf: PlainNotification = { Content = msg }

            do! lspClient.NotifyCancelledRequest ntf
          | NotificationEvent.AnalyzerMessage(messages, file, version) ->
            let uri = Path.LocalPathToUri file

            match messages with
            | [||] -> do! diagnosticCollections.SetForAndWait(uri, externalAnalyzersKind, version, [||])
            | messages ->
              let diags =
                messages
                |> Array.map (fun m ->
                  let range = fcsRangeToLsp m.Range

                  let severity =
                    match m.Severity with
                    | FSharp.Analyzers.SDK.Severity.Hint -> DiagnosticSeverity.Hint
                    | FSharp.Analyzers.SDK.Severity.Info -> DiagnosticSeverity.Information
                    | FSharp.Analyzers.SDK.Severity.Warning -> DiagnosticSeverity.Warning
                    | FSharp.Analyzers.SDK.Severity.Error -> DiagnosticSeverity.Error

                  let fixes =
                    match m.Fixes with
                    | [] -> None
                    | fixes ->
                      fixes
                      |> List.map (fun fix ->
                        {
                          Range = fcsRangeToLsp fix.FromRange
                          NewText = fix.ToText
                        })
                      |> Ionide.LanguageServerProtocol.Server.serialize
                      |> Some

                  {
                    Range = range
                    Code = Option.ofObj m.Code |> Option.map U2.C2
                    Severity = Some severity
                    Source = Some $"F# Analyzers (%s{m.Type})"
                    Message = m.Message
                    RelatedInformation = None
                    Tags = None
                    CodeDescription = None
                    Data = fixes
                  })

              do! diagnosticCollections.SetForAndWait(uri, externalAnalyzersKind, version, diags)
          | NotificationEvent.TestDetected(file, tests) ->
            let rec map
              (r: TestAdapter.TestAdapterEntry<FSharp.Compiler.Text.range>)
              : TestAdapter.TestAdapterEntry<Ionide.LanguageServerProtocol.Types.Range> =
              {
                Id = r.Id
                List = r.List
                Name = r.Name
                Type = r.Type
                ModuleType = r.ModuleType
                Range = fcsRangeToLsp r.Range
                Childs = ResizeArray(r.Childs |> Seq.map map)
              }

            do!
              {
                File = Path.LocalPathToUri file
                Tests = tests |> Array.map map
              }
              |> lspClient.NotifyTestDetected

        with ex ->
          logger.error (
            Log.setMessage "Exception while handling command event {evt}: {ex}"
            >> Log.addContextDestructured "evt" n
            >> Log.addContext "ex" ex.Message
          )

        completion |> Option.iter (fun value -> value.TrySetResult() |> ignore)
      }
      |> fun work -> Async.StartImmediate(work, ct)
    with :? OperationCanceledException ->
      ()


  do
    disposables.Add(
      (notifications.Publish :> IObservable<_>)
        // .BufferedDebounce(TimeSpan.FromMilliseconds(200.))
        // .SelectMany(fun l -> l.Distinct())
        .Subscribe(fun e -> handleCommandEvents e)
    )

  let getLastUTCChangeForFile (filePath: string<LocalPath>) =
    AdaptiveFile.GetLastWriteTimeUtc(UMX.untag filePath)
    |> AVal.map (fun writeTime -> filePath, writeTime)

  let createVolatileFileFromDisk lastTouched (file: string<LocalPath>) =
    async {
      if File.Exists(UMX.untag file) then
        let! source = SourceTextFactory.readFile file sourceTextFactory

        return
          {
            LastTouched = lastTouched
            Source = source
            Version = 0
          }

      else // When a user does "File -> New Text File -> Select a language -> F#" without saving, the file won't exist
        return
          {
            LastTouched = DateTime.UtcNow
            Source = sourceTextFactory.Create(file, "")
            Version = 0
          }
    }

  let addAValLogging cb (aval: aval<_>) =
    let cb = aval.AddWeakMarkingCallback(cb)
    aval |> AVal.mapDisposableTuple (fun x -> x, cb)

  let projectFileChanges project (filePath: string<LocalPath>) =
    let file = getLastUTCChangeForFile filePath

    let logMsg () =
      logger.info (Log.setMessageI $"Loading {project:project} because of {filePath:filePath}")

    file |> addAValLogging logMsg

  let loader = cval<Ionide.ProjInfo.IWorkspaceLoader> workspaceLoader

  let binlogConfig =
    aval {
      let! generateBinLog = config |> AVal.map (fun c -> c.GenerateBinlog)
      and! rootPath = rootPath

      match generateBinLog, rootPath with
      | _, None
      | false, _ -> return Ionide.ProjInfo.BinaryLogGeneration.Off
      | true, Some rootPath ->
        return Ionide.ProjInfo.BinaryLogGeneration.Within(DirectoryInfo(Path.Combine(rootPath, ".ionide")))
    }

  let workspacePaths: ChangeableValue<WorkspaceChosen> =
    cval WorkspaceChosen.NotChosen

  let noopDisposable =
    { new IDisposable with
        member this.Dispose() : unit = ()
    }

  let adaptiveWorkspacePaths =
    workspacePaths
    |> AVal.map (fun wsp ->
      match wsp with
      | WorkspaceChosen.Projs projs ->
        let projChanges =
          projs
          |> ASet.ofSeq
          |> ASet.mapAtoAMap (UMX.untag >> AdaptiveFile.GetLastWriteTimeUtc)

        let cb =
          projChanges.AddWeakCallback(fun _old delta ->
            logger.info (
              Log.setMessage "Loading projects because of {delta}"
              >> Log.addContextDestructured "delta" delta
            ))

        projChanges |> AdaptiveWorkspaceChosen.Projs, cb

      | WorkspaceChosen.NotChosen -> AdaptiveWorkspaceChosen.NotChosen, noopDisposable

    )
    |> AVal.mapDisposableTuple (id)

  let clientCapabilities = cval<ClientCapabilities option> None

  let glyphToCompletionKind =
    clientCapabilities |> AVal.map (glyphToCompletionKindGenerator)

  let glyphToSymbolKind = clientCapabilities |> AVal.map glyphToSymbolKindGenerator

  let tryFindProp name (props: list<Types.Property>) =
    match props |> Seq.tryFind (fun x -> x.Name = name) with
    | Some v -> v.Value |> Option.ofObj
    | None -> None

  let (|ProjectAssetsFile|_|) (props: list<Types.Property>) = tryFindProp "ProjectAssetsFile" props

  let (|BaseIntermediateOutputPath|_|) (props: list<Types.Property>) = tryFindProp "BaseIntermediateOutputPath" props

  let (|MSBuildAllProjects|_|) (props: list<Types.Property>) =
    tryFindProp "MSBuildAllProjects" props
    |> Option.map (fun v -> v.Split(';', StringSplitOptions.RemoveEmptyEntries))

  let workspaceWatches = new Disposables.SerialDisposable()
  do disposables.Add workspaceWatches

  let loadProjects (loader: IWorkspaceLoader) binlogConfig projects =
    let watchers = new ProjectInputs.GlobWatchers()
    workspaceWatches.Disposable <- watchers
    logger.debug (Log.setMessageI $"Enter loading projects")

    projects
    |> AMap.mapA (fun (path: string<LocalPath>) timestamp -> ProjectInputs.watch watchers (UMX.untag path) timestamp)
    |> AMap.mapWithAdditionalDependencies (fun projects ->

      logger.debug (Log.setMessageI $"Enter loading projects mapWithAdditionalDependencies")

      projects
      |> Seq.iter (fun (proj: string<LocalPath>, _) ->
        let not =
          UMX.untag proj |> ProjectResponse.ProjectLoading |> NotificationEvent.Workspace

        triggerNotification not CancellationToken.None)

      use progressReport = new ServerProgressReport(lspClient)

      progressReport.Begin ($"Loading {projects.Count} Projects") (CancellationToken.None)
      |> ignore<Task<unit>>

      let projectOptions =
        loader.LoadProjects(
          projects |> Seq.map (fst >> UMX.untag) |> Seq.toList,
          TestServer.TestProject.requiredCustomProperties,
          binlogConfig
        )
        |> Seq.toList

      for p in projectOptions do
        logger.info (
          Log.setMessage "Found BaseIntermediateOutputPath of {path}"
          >> Log.addContextDestructured "path" ((|BaseIntermediateOutputPath|_|) p.Properties)
        )

        logger.info (
          Log.setMessage "ProjectLoaded {file}"
          >> Log.addContextDestructured "file" p.ProjectFileName
        )



      let referenceInputs =
        ProjectInputs.watchReferences watchers (Utils.normalizePath >> projects.ContainsKey) projectOptions

      // Collect other files that should trigger a reload of a project
      let additionalDependencies (p: Types.ProjectOptions) =
        [
          let projectFileChanges = projectFileChanges p.ProjectFileName

          match p.Properties with
          | ProjectAssetsFile v -> yield projectFileChanges (Utils.normalizePath v)
          | _ -> ()

          let objPath = (|BaseIntermediateOutputPath|_|) p.Properties

          let isWithinObjFolder (file: string) =
            match objPath with
            | None -> true // if no obj folder provided assume we should track this file
            | Some objPath -> file.Contains(objPath)

          match p.Properties with
          | MSBuildAllProjects v ->
            yield!
              v
              |> Array.choose (fun x ->
                if x.EndsWith(".props", StringComparison.Ordinal) && isWithinObjFolder x then
                  Utils.normalizePath x |> projectFileChanges |> Some
                else
                  None)
          | _ -> ()
        ]

      HashMap.ofList
        [
          for p in projectOptions do
            let dependencies =
              [
                yield! referenceInputs p
                for dep in additionalDependencies p do
                  yield dep :> IAdaptiveValue
              ]

            Utils.normalizePath p.ProjectFileName, (p, dependencies)
        ])
    |> AMap.toAVal
    |> AVal.map (fun loaded ->
      // A client can add files as soon as it receives this notification.
      // Force the map, including referenced projects' watchers, first.
      let notification = ProjectResponse.WorkspaceLoad true |> NotificationEvent.Workspace
      triggerNotification notification CancellationToken.None
      loaded)

  let openFilesTokens =
    ConcurrentDictionary<string<LocalPath>, CancellationTokenSource>()

  /// The nodes the last discovery of each Microsoft.Testing.Platform application found, as parents
  /// by their uid, by the path of the application. A run does not report the parents of its tests
  /// again, so their full names are built from these.
  let discoveredMtpParents =
    ConcurrentDictionary<string, Map<string, TestServer.TestItem.ParentNodeInfo>>()

  let tryGetOpenFileToken filePath =
    match openFilesTokens.TryGetValue(filePath) with
    | (true, v) -> Some v
    | _ -> None

  let getOpenFileTokenOrDefault filePath =
    match tryGetOpenFileToken filePath with
    | Some v -> v.Token
    | None -> CancellationToken.None

  let openFiles = cmap<string<LocalPath>, cval<VolatileFile>>()
  let openFilesReadOnly = openFiles |> AMap.map (fun _ x -> x :> aval<_>)

  let textChanges =
    cmap<string<LocalPath>, cset<DidChangeTextDocumentParams * DateTime>>()

  let textChangesReadOnly = textChanges |> AMap.map (fun _ x -> x :> aset<_>)

  let logTextChange (v: VolatileFile) =
    logger.debug (
      Log.setMessage "TextChanged for file : {fileName} {touched} {version}"
      >> Log.addContextDestructured "fileName" v.FileName
      >> Log.addContextDestructured "touched" v.LastTouched
      >> Log.addContextDestructured "version" v.Version
    )

  let openFilesWithChanges: amap<_, aval<VolatileFile>> =
    openFilesReadOnly
    |> AMap.map (fun filePath file ->
      aval {
        let! file = file
        and! changes = textChangesReadOnly |> AMap.tryFind filePath

        match changes with
        | None -> return file
        | Some c ->
          let! ps = c |> ASet.toAVal

          let changes =
            ps
            |> Seq.sortBy (fun (x, _) -> x.TextDocument.Version)
            |> Seq.collect (fun (p, touched) ->
              p.ContentChanges |> Array.map (fun x -> x, p.TextDocument.Version, touched))

          let file =
            (file, changes)
            ||> Seq.fold (fun text (change, version, touched) ->
              match change with
              | U2.C2 change -> // replace entire content
                VolatileFile.Create(sourceTextFactory.Create(filePath, change.Text), version, touched)
              | U2.C1 change ->
                // replace just this slice
                let fcsRangeToReplace = protocolRangeToRange (UMX.untag filePath) change.Range

                try
                  match text.Source.ModifyText(fcsRangeToReplace, change.Text) with
                  | Ok text -> VolatileFile.Create(text, version, touched)

                  | Error message ->
                    logger.error (
                      Log.setMessage
                        "Error applying {change} to document {file} for version {version} - {range} : {message} "
                      >> Log.addContextDestructured "file" filePath
                      >> Log.addContextDestructured "version" version
                      >> Log.addContextDestructured "message" message
                      >> Log.addContextDestructured "range" fcsRangeToReplace
                      >> Log.addContextDestructured "change" change
                    )

                    text
                with e ->
                  logger.error (
                    Log.setMessage "Error applying {change} to document {file} for version {version} - {range}"
                    >> Log.addContextDestructured "file" filePath
                    >> Log.addContextDestructured "range" fcsRangeToReplace
                    >> Log.addContextDestructured "version" version
                    >> Log.addContextDestructured "change" change
                    >> Log.addExn e
                  )

                  text)

          logTextChange file
          return file
      })

  let projectOptions =
    asyncAVal {
      let! wsp =
        adaptiveWorkspacePaths
        |> addAValLogging (fun () ->
          logger.info (Log.setMessage "Loading projects because adaptiveWorkspacePaths change"))


      match wsp with
      | AdaptiveWorkspaceChosen.NotChosen ->
        workspaceWatches.Disposable <- noopDisposable
        return HashMap.empty
      | AdaptiveWorkspaceChosen.Projs projects ->
        let! loader =
          loader
          |> addAValLogging (fun () -> logger.info (Log.setMessage "Loading projects because WorkspaceLoader change"))

        and! binlogConfig =
          binlogConfig
          |> addAValLogging (fun () -> logger.info (Log.setMessage "Loading projects because binlogConfig change"))

        // need to bind to a single value to keep the threadpool from being exhausted as LoadingProjects can be a long running operation
        // and when other adaptive values await on this, the scheduler won't block those other tasks
        let! projects = loadProjects loader binlogConfig projects

        and! checker = checker
        checker.ClearCaches()
        return projects
    }


  let createSnapshots useBuiltProjectReferences projectOptions =
    Snapshots.createSnapshots
      useBuiltProjectReferences
      openFilesWithChanges
      (AVal.constant sourceTextFactory)
      (AMap.ofHashMap projectOptions)
    |> AMap.map (fun _ (proj, snap) ->
      {
        ProjectOptions = proj
        FSharpProjectCompilerOptions = snap |> AVal.map CompilerProjectOption.TransparentCompiler
        LanguageVersion = LanguageVersionShim.fromOtherOptions proj.OtherOptions
      })

  let createOptions useBuiltProjectReferences projectOptions =
    let projectOptions = HashMap.toValueList projectOptions
    let fsharpOptions = projectOptions |> FCS.mapManyOptions |> Seq.toList

    List.zip projectOptions fsharpOptions
    |> List.map (fun (projectOption, fso) ->

      let langversion = LanguageVersionShim.fromFSharpProjectOptions fso

      // Set some default values as FCS uses these for identification/caching purposes
      let fso =
        { fso with
            SourceFiles = fso.SourceFiles |> Array.map (Utils.normalizePath >> UMX.untag)
            Stamp = fso.Stamp |> Option.orElse (Some DateTime.UtcNow.Ticks)
            ProjectId = fso.ProjectId |> Option.orElse (Some(Guid.NewGuid().ToString()))
            // Without the in-memory references, FCS reads a referenced project from the output DLL on its command line.
            ReferencedProjects =
              if useBuiltProjectReferences then
                [||]
              else
                fso.ReferencedProjects
        }
        |> CompilerProjectOption.BackgroundCompiler

      Utils.normalizePath projectOption.ProjectFileName,
      {
        FSharpProjectCompilerOptions = AVal.constant fso
        LanguageVersion = langversion
        ProjectOptions = projectOption
      })
    |> AMap.ofList

  let loadedProjects =
    asyncAVal {
      let! projectOptions = projectOptions

      and! useBuiltProjectReferences =
        config |> AVal.map (fun c -> c.DisableInMemoryProjectReferences)

      if useTransparentCompiler then
        return createSnapshots useBuiltProjectReferences projectOptions
      else
        return createOptions useBuiltProjectReferences projectOptions
    }



  let getAllLoadedProjects =
    asyncAVal {
      let! loadedProjects = loadedProjects

      return!
        loadedProjects
        |> AMap.mapA (fun _ v -> v.FSharpProjectCompilerOptions |> AVal.map (fun _ -> v))
        |> AMap.toAVal
        |> AVal.map HashMap.toValueList

    }

  let analyzerPaths =
    aval {
      let! rootPath = rootPath
      and! analyzerPaths = config |> AVal.map (fun c -> c.AnalyzersPath)

      return
        analyzerPaths
        |> Array.choose (fun analyzerPath ->
          rootPath
          |> Option.map (fun workspacePath ->

            if
              System.IO.Path.IsPathRooted analyzerPath
            // if analyzer is using absolute path, use it as is
            then
              analyzerPath
            // otherwise, it is a relative path and should be combined with the workspace path
            else
              System.IO.Path.Combine(workspacePath, analyzerPath)))
    }

  let analyzersConfigChanges =
    asyncAVal {
      let! enableAnalyzers = config |> AVal.map (fun c -> c.EnableAnalyzers)
      and! includeAnalyzers = config |> AVal.map (fun c -> c.IncludeAnalyzers)
      and! excludeAnalyzers = config |> AVal.map (fun c -> c.ExcludeAnalyzers)
      and! analyzerPaths = analyzerPaths
      and! loadedProjects = getAllLoadedProjects

      return enableAnalyzers, includeAnalyzers, excludeAnalyzers, analyzerPaths, loadedProjects
    }

  do
    analyzersConfigChanges.AddCallback(
      true,
      fun (enableAnalyzers, includeAnalyzers, excludeAnalyzers, analyzerPaths, loadedProjects) ->
        async { loadAnalyzers enableAnalyzers includeAnalyzers excludeAnalyzers analyzerPaths loadedProjects }
    )
    |> disposables.Add


  // Cancelled on Dispose, so analysis started before it does not reach the client after it. Not disposed: a file
  // checked while Dispose runs still links to it.
  let disposed = new CancellationTokenSource()

  do
    disposables.Add
    <| fileChecked.Publish.Subscribe(fun (checkedFile) ->
      let cancellation =
        CancellationTokenSource.CreateLinkedTokenSource(checkedFile.CancellationToken, disposed.Token)

      async {
        // An exception that escapes Async.Start ends the process.
        try
          let config = config |> AVal.force
          let file = checkedFile.VolatileFile

          let analyze isSuperseded =
            async {
              // Runs for an empty file too: it takes back what the analyzers reported before the file was emptied.
              do! builtInCompilerAnalyzers config isSuperseded file checkedFile.ParseAndCheckResults

              if checkedFile.VolatileFile.Source.Length > 0 && config.EnableAnalyzers then
                let analyzerPaths = analyzerPaths |> AVal.force

                do!
                  runAnalyzers
                    isSuperseded
                    config
                    analyzerPaths
                    checkedFile.ParseAndCheckResults
                    checkedFile.VolatileFile
                    checkedFile.Options
                    checkedFile.CompilerOptions
              else
                try
                  do!
                    asyncEx {
                      let! ct = Async.CancellationToken
                      use! _l = externalAnalyzersPublishLocker.LockAsync(ct)

                      if not (isSuperseded ()) then
                        do!
                          diagnosticCollections.ClearForAndWait(
                            Path.LocalPathToUri file.FileName,
                            externalAnalyzersKind,
                            file.Version
                          )
                    }
                with
                | :? OperationCanceledException -> ()
                // fsharp/documentAnalyzed is still sent.
                | e -> logger.error (Log.setMessage "Clearing the external analyzers failed" >> Log.addExn e)
            }

          // Inside async: the call itself sends the notification.
          let notify =
            async {
              do!
                lspClient.NotifyDocumentAnalyzed
                  {
                    TextDocument =
                      {
                        Uri = checkedFile.VolatileFile.FileName |> Path.LocalPathToUri
                        Version = checkedFile.VolatileFile.Version
                      }
                  }
            }

          do! analysisBatches.Run(file.FileName, file.Version, analyze, notify)
        with
        | :? OperationCanceledException -> ()
        | ex -> logger.error (Log.setMessage "Analyzing a checked file failed" >> Log.addExn ex)
      }
      |> fun work -> Async.StartAsTask(work, cancellationToken = cancellation.Token)
      // Also when the work was cancelled before it started, and the try above never ran.
      |> fun work -> work.ContinueWith(fun (_: Task<unit>) -> cancellation.Dispose()) |> ignore)



  /// <summary>
  /// Evaluates the adaptive value <see cref='F:getAllLoadedProjects '/> and returns its current value.
  /// This should not be used inside the adaptive evaluation of other AdaptiveObjects since it does not track dependencies.
  /// </summary>
  /// <returns>A list of FSharpProjectOptions</returns>
  let forceLoadProjects () = getAllLoadedProjects |> AsyncAVal.forceAsync

  do
    // Reload Projects with some debouncing if `loadedProjectOptions` is out of date.
    AVal.Observable.onOutOfDateWeak projectOptions
    |> Observable.throttleOn Concurrency.NewThreadScheduler.Default (TimeSpan.FromMilliseconds(200.))
    |> Observable.observeOn Concurrency.NewThreadScheduler.Default
    |> Observable.subscribe (fun _ ->
      async {
        // An exception that escapes Async.Start ends the process.
        try
          do! forceLoadProjects () |> Async.Ignore
        with
        | :? OperationCanceledException -> ()
        | ex -> logger.error (Log.setMessage "Reloading projects failed" >> Log.addExn ex)
      }
      |> Async.Start)
    |> disposables.Add

  let sourceFileToProjectOptions =
    asyncAVal {
      let! loadedProjects = loadedProjects
      return SourceFileIndex.create loadedProjects
    }

  let cancelToken filePath version (cts: CancellationTokenSource) =

    try
      logger.info (
        Log.setMessage "Cancelling {filePath} - {version}"
        >> Log.addContextDestructured "filePath" filePath
        >> Log.addContextDestructured "version" version
      )

      cts.Cancel()
      cts.Dispose()
    with
    | :? OperationCanceledException
    | :? ObjectDisposedException as e when e.Message.Contains("CancellationTokenSource has been disposed") ->
      // ignore if already cancelled
      ()

  let resetCancellationToken (filePath: string<LocalPath>) version =
    let adder _ = new CancellationTokenSource()

    let updater _key value =
      cancelToken filePath version value
      new CancellationTokenSource()

    openFilesTokens.AddOrUpdate(filePath, adder, updater).Token


  let updateOpenFiles (file: VolatileFile) =
    let adder _ = cval file

    let updater _ (v: cval<_>) = v.Value <- file

    resetCancellationToken file.FileName file.Version |> ignore<CancellationToken>

    transact (fun () -> openFiles.AddOrElse(file.Source.FileName, adder, updater))

  let updateTextChanges filePath ((changes: DidChangeTextDocumentParams, _) as p) =

    let adder _ = cset<_> [ p ]
    let updater _ (v: cset<_>) = v.Add p |> ignore<bool>

    resetCancellationToken filePath changes.TextDocument.Version
    |> ignore<CancellationToken>

    transact (fun () -> textChanges.AddOrElse(filePath, adder, updater))

  let isFileOpen file = openFiles |> AMap.tryFindA file |> AVal.map (Option.isSome)

  let findFileInOpenFiles file = openFilesWithChanges |> AMap.tryFindA file

  let forceFindOpenFile filePath = findFileInOpenFiles filePath |> AVal.force


  let forceFindOpenFileOrRead file =
    asyncOption {

      match findFileInOpenFiles file |> AVal.force with
      | Some s -> return s
      | None ->
        // TODO: Log how many times this kind area gets hit and possibly if this should be rethought
        try
          logger.debug (
            Log.setMessage "forceFindOpenFileOrRead else - {file}"
            >> Log.addContextDestructured "file" file
          )

          let lastTouched = File.getLastWriteTimeOrDefaultNow file

          return! createVolatileFileFromDisk lastTouched file

        with e ->
          logger.warn (
            Log.setMessage "Could not read file {file}"
            >> Log.addContextDestructured "file" file
            >> Log.addExn e
          )

          return! None
    }
    |> Async.map (Result.ofOption (fun () -> $"Could not read file: {file}"))

  do
    let fileShimChanges = openFilesWithChanges |> AMap.mapA (fun _ v -> v)
    // let cachedFileContents = cachedFileContents |> cmap.mapA (fun _ v -> v)

    let filesystemShim file =
      // GetLastWriteTimeShim gets called _a lot_ and when we do checks on save we use Async.Parallel for type checking.
      // Adaptive uses lots of locks under the covers, so many threads can get blocked waiting for data.
      // flattening openFilesWithChanges makes this check a lot quicker as it's not needing to recalculate each value.

      fileShimChanges |> AMap.force |> HashMap.tryFind file

    SharedFileSystem.register filesystemShim |> disposables.Add

  /// <summary>Parses a source code for a file and caches the results. Returns an AST that can be traversed for various features.</summary>
  /// <param name="checker">The FSharpCompilerServiceChecker.</param>
  /// <param name="file">The source to be parsed.</param>
  /// <param name="compilerOptions">The project of the file, for its parsing options.</param>
  /// <param name="isOpen">Whether the file is open, so it is type checked too.</param>
  /// <returns></returns>
  let parseFile
    (checker: FSharpCompilerServiceChecker)
    (file: VolatileFile)
    (compilerOptions: CompilerProjectOption)
    (isOpen: bool)
    =
    async {
      let! result =
        match compilerOptions with
        // The transparent compiler keeps a parse with the snapshot for the type check.
        // An open file is type checked, so it is parsed with the snapshot to not parse it twice.
        | CompilerProjectOption.TransparentCompiler snap when isOpen -> checker.ParseFile(file.FileName, snap)
        | _ -> checker.ParseFile(file.FileName, file.Source, compilerOptions)

      let! ct = Async.CancellationToken
      fileParsed.Trigger(result, compilerOptions, ct)
      return result
    }


  /// <summary>Parses the files of the test projects in the workspace, to find their tests.</summary>
  let parseAllFiles () =
    asyncAVal {
      let! projects = getAllLoadedProjects
      and! (checker: FSharpCompilerServiceChecker) = checker


      let! projects =
        projects
        |> List.map (fun p -> p.FSharpProjectCompilerOptions)
        |> ASet.ofList
        |> ASet.mapA id
        |> ASet.toAVal

      let testProjects, otherProjects =
        projects
        |> HashSet.toArray
        |> Array.partition (fun proj -> (tryGetTestDetector proj).IsSome)

      return!
        async {
          let! ct = Async.CancellationToken

          // Files outside test projects have no tests, so they are not parsed. They get an empty notification,
          // so the client drops tests it got before, e.g. when the project referenced a test framework.
          let testFiles =
            testProjects
            |> Array.collect (fun proj -> List.toArray proj.SourceFilesTagged)
            |> HashSet.ofArray

          for proj in otherProjects do
            for filePath in proj.SourceFilesTagged do
              if not (testFiles.Contains filePath) then
                triggerNotification (NotificationEvent.TestDetected(filePath, [||])) ct

          // The parse results are not added to the cache of the checker:
          // test detection is done with them, and the cache would keep the whole workspace alive.
          return!
            testProjects
            |> Array.collect (fun proj -> proj.SourceFilesTagged |> List.toArray |> Array.map (fun s -> proj, s))
            |> Array.map (fun (proj, filePath) ->
              asyncResult {
                let! vFile = forceFindOpenFileOrRead filePath
                let! result = checker.ParseFile(vFile.FileName, vFile.Source, proj, cache = false)
                fileParsed.Trigger(result, proj, ct)
                return result
              })
            |> Async.Parallel
        }
    }

  let forceFindSourceText filePath = forceFindOpenFileOrRead filePath |> AsyncResult.map (fun f -> f.Source)


  let openFilesToChangesAndProjectOptions =
    openFilesWithChanges
    |> AMapAsync.mapAVal (fun filePath file ctok ->
      if Utils.isAScript (UMX.untag filePath) then
        asyncAVal {
          let! (checker: FSharpCompilerServiceChecker) = checker
          and! tfmConfig = tfmConfig

          let! projs =
            asyncResult {
              let cts = getOpenFileTokenOrDefault filePath
              use linkedCts = CancellationTokenSource.CreateLinkedTokenSource(ctok, cts)

              try

                let! (opts, errors) =
                  if useTransparentCompiler then
                    checker.GetProjectSnapshotsFromScript(filePath, file.Source, tfmConfig)
                    |> Async.withCancellation linkedCts.Token
                    |> Async.map (fun (snap, diags) -> CompilerProjectOption.TransparentCompiler snap, diags)

                  else
                    checker.GetProjectOptionsFromScript(filePath, file.Source, tfmConfig)
                    |> Async.withCancellation linkedCts.Token
                    |> Async.map (fun (snap, diags) -> CompilerProjectOption.BackgroundCompiler snap, diags)

                opts |> scriptFileProjectOptions.Trigger
                let diags = errors |> Array.ofList |> Array.map fcsErrorToDiagnostic

                diagnosticCollections.SetFor(
                  Path.LocalPathToUri filePath,
                  "F# Script Project Options",
                  file.Version,
                  diags
                )

                let projectOptions: Types.ProjectOptions =
                  let projectSdkInfo: Types.ProjectSdkInfo =
                    {
                      IsTestProject = false
                      Configuration = ""
                      IsPackable = false
                      TargetFramework = ""
                      TargetFrameworkIdentifier = ""
                      TargetFrameworkVersion = ""
                      MSBuildAllProjects = []
                      MSBuildToolsVersion = ""
                      ProjectAssetsFile = ""
                      RestoreSuccess = true
                      Configurations = []
                      TargetFrameworks = []
                      RunArguments = None
                      RunCommand = None
                      IsPublishable = None
                    }

                  {
                    ProjectId = opts.ProjectId
                    ProjectFileName = opts.ProjectFileName
                    TargetFramework = ""
                    SourceFiles = opts.SourceFilesTagged |> List.map (UMX.untag)
                    OtherOptions = opts.OtherOptions
                    ReferencedProjects = []
                    PackageReferences = []
                    LoadTime = opts.LoadTime
                    TargetPath = ""
                    TargetRefPath = None
                    ProjectOutputType = Types.ProjectOutputType.Exe
                    ProjectSdkInfo = projectSdkInfo
                    Items = []
                    Properties = []
                    CustomProperties = []
                    AllProperties = Map.empty
                    AllItems = Map.empty
                    Analyzers = []

                  }

                return
                  {
                    FSharpProjectCompilerOptions = opts |> AVal.constant
                    LanguageVersion = LanguageVersionShim.fromOtherOptions opts.OtherOptions
                    ProjectOptions = projectOptions
                  }
                  |> List.singleton

              with e ->
                logger.error (
                  Log.setMessage "Error getting project options for {filePath}"
                  >> Log.addContextDestructured "filePath" filePath
                  >> Log.addExn e
                )

                return! Error $"Error getting project options for {filePath} - {e.Message}"
            }

          return file, projs
        }
      else
        asyncAVal {
          let! sourceFileToProjectOptions = sourceFileToProjectOptions

          let! projs =
            sourceFileToProjectOptions
            |> AMap.tryFindR
              $"Couldn't find {filePath} in LoadedProjects. Have the projects loaded yet or have you tried restoring your project/solution?"
              filePath

          return file, projs
        })

  let allFSharpFilesAndProjectOptions =
    asyncAVal {
      let wins = openFilesToChangesAndProjectOptions

      let! sourceFileToProjectOptions = sourceFileToProjectOptions

      let loses =
        sourceFileToProjectOptions
        |> AMap.map (fun file proj ->
          asyncAVal {
            let! lastTouched = AdaptiveFile.GetLastWriteTimeUtc(UMX.untag file)
            let! vFile = createVolatileFileFromDisk lastTouched file

            return vFile, Ok proj
          })

      return AMap.union loses wins
    }

  let allFilesToFSharpProjectOptions =
    asyncAVal {
      let! allFSharpFilesAndProjectOptions = allFSharpFilesAndProjectOptions

      return
        allFSharpFilesAndProjectOptions
        |> AMapAsync.mapAsyncAVal (fun _filePath (options) _ctok -> AsyncAVal.constant options)
    }

  let allFilesParsed =
    asyncAVal {
      let! allFSharpFilesAndProjectOptions = allFSharpFilesAndProjectOptions

      return
        allFSharpFilesAndProjectOptions
        |> AMapAsync.mapAsyncAVal (fun filePath (file, options) _ctok ->
          asyncAVal {
            let! (checker: FSharpCompilerServiceChecker) = checker
            and! selectProject = projectSelector
            and! isOpen = isFileOpen filePath

            let loadedProject =
              options |> Result.bind (fun p -> selectProject.FindProject(filePath, p))

            match loadedProject with
            | Ok x ->
              let! snap = x.FSharpProjectCompilerOptions
              let! r = parseFile checker file snap isOpen
              return Ok r
            | Error e -> return Error e
          })
    }

  let getAllFilesToProjectOptions () =
    async {
      let! allFilesToFSharpProjectOptions =
        allFilesToFSharpProjectOptions |> AsyncAVal.forceAsync

      return!
        allFilesToFSharpProjectOptions
        // |> AMap.toASetValues
        |> AMap.force
        |> HashMap.toArray
        |> Array.map (fun (sourceTextPath, projects) ->
          async {
            let! projs = AsyncAVal.forceAsync projects
            return sourceTextPath, projs
          })
        |> Async.parallel75
    }


  let getAllFilesToProjectOptionsSelected () =
    async {
      let! set = getAllFilesToProjectOptions ()
      let selectProject = projectSelector |> AVal.force
      let findProject file projects = selectProject.FindProject(file, projects)

      return
        set
        |> Array.choose (fun (k, (_, v)) ->
          v
          |> Result.bind (findProject k)
          |> Result.toOption
          |> Option.map (fun v -> k, v))
    }

  let getAllProjectOptions () =
    async {
      let! allFilesToFSharpProjectOptions =
        allFilesToFSharpProjectOptions |> AsyncAVal.forceAsync

      let! set =
        allFilesToFSharpProjectOptions
        |> AMap.toASetValues
        |> ASet.force
        |> HashSet.toArray
        |> Array.map (AsyncAVal.forceAsync)
        |> Async.parallel75

      let set = set |> Array.choose (snd >> Result.toOption)

      return set |> Array.collect (List.toArray)
    }

  let getAllFSharpProjectOptions () =
    getAllProjectOptions ()
    |> Async.map (Array.map (fun x -> AVal.force x.FSharpProjectCompilerOptions))


  let getProjectOptionsForFile (filePath: string<LocalPath>) =
    asyncAVal {
      let! allFilesToFSharpProjectOptions = allFilesToFSharpProjectOptions

      match! allFilesToFSharpProjectOptions |> AMapAsync.tryFindA filePath with
      | Some(_, projs) -> return projs
      | None -> return Error $"Couldn't find project for {filePath}. Have you tried restoring your project/solution?"
    }

  let autoCompleteItems
    : cmap<
        DeclName,
        DeclarationListItem *
        Position *
        string<LocalPath> *
        (Position -> option<string>) *
        FSharp.Compiler.Syntax.ParsedInput
       > =
    cmap ()

  let getAutoCompleteByDeclName name = autoCompleteItems |> AMap.tryFind name

  let autoCompleteNamespaces =
    autoCompleteItems
    |> AMap.choose (fun _name (d, pos, _fn, getLine, ast) ->

      Commands.calculateNamespaceInsert (fun () -> Some ast) d pos getLine)

  let getAutoCompleteNamespacesByDeclName name = autoCompleteNamespaces |> AMap.tryFind name


  /// <summary>Gets Parse and Check results of a given file while also handling other concerns like Progress, Logging, Eventing.</summary>
  /// <param name="checker">The FSharpCompilerServiceChecker.</param>
  /// <param name="file">The name of the file in the project whose source to find a typecheck.</param>
  /// <param name="options">The options for the project or script.</param>
  /// <param name="compilerOptions">The compiler options for the project or script.</param>
  /// <param name="shouldCache">Determines if the typecheck should be cached for autocompletions.</param>
  /// <returns></returns>
  let parseAndCheckFile
    (checker: FSharpCompilerServiceChecker)
    (file: VolatileFile)
    (options: LoadedProject)
    (compilerOptions: CompilerProjectOption)
    shouldCache
    =
    asyncEx {
      let tags =
        [
          SemanticConventions.fsac_sourceCodePath, box (UMX.untag file.Source.FileName)
          SemanticConventions.projectFilePath, box (options.ProjectFileName)
          "source.length", box (file.Source.Length)
          "source.version", box (file.Version)

        ]

      let! ct = Async.CancellationToken
      use! _l = typecheckLocker.LockAsync ct
      use _ = fsacActivitySource.StartActivityForType(thisType, tags = tags)


      logger.info (
        Log.setMessage "Getting typecheck results for {file} - {hash} - {date}"
        >> Log.addContextDestructured "file" file.Source.FileName
        >> Log.addContextDestructured "hash" (file.Source.GetHashCode())
        >> Log.addContextDestructured "date" (file.LastTouched)
      )


      // The token of this scope is not used: a cancelled check of an open file would stay cached until the file changes.
      // The dependent-file check links the token of its batch instead.
      use _progress =
        typecheckProgressReporter.Begin(Path.GetFileName(UMX.untag file.Source.FileName))

      let! result =
        match compilerOptions with
        | CompilerProjectOption.TransparentCompiler snap ->
          checker.ParseAndCheckFileInProject(file.Source.FileName, snap, shouldCache = shouldCache)
        | CompilerProjectOption.BackgroundCompiler opts ->
          checker.ParseAndCheckFileInProject(
            file.Source.FileName,
            file.Version,
            file.Source,
            opts,
            shouldCache = shouldCache
          )


      let! ct = Async.CancellationToken

      triggerNotification (NotificationEvent.FileParsed(file.Source.FileName)) ct

      match result with
      | Error e ->
        logger.error (
          Log.setMessage "Typecheck failed for {file} with {error}"
          >> Log.addContextDestructured "file" file.FileName
          >> Log.addContextDestructured "error" e
        )

        return Error e
      | Ok parseAndCheck ->
        logger.info (
          Log.setMessage "Typecheck completed successfully for {file}"
          >> Log.addContextDestructured "file" file.Source.FileName
        )


        fileParsed.Trigger(parseAndCheck.GetParseResults, compilerOptions, ct)

        let checkErrors = parseAndCheck.GetParseResults.Diagnostics
        let parseErrors = parseAndCheck.GetCheckResults.Diagnostics

        let errors =
          Array.append checkErrors parseErrors
          |> Array.distinctBy (fun e ->
            e.Severity, e.ErrorNumber, e.StartLine, e.StartColumn, e.EndLine, e.EndColumn, e.Message)

        do! triggerNotificationAndWait (NotificationEvent.ParseError(errors, file.Source.FileName, file.Version)) ct

        fileChecked.Trigger(
          {
            Options = options
            CompilerOptions = compilerOptions
            ParseAndCheckResults = parseAndCheck
            VolatileFile = file
            CancellationToken = ct
          }
        )


        return Ok parseAndCheck
    }

  /// Bypass Adaptive checking and tell the checker to check a file
  let bypassAdaptiveTypeCheck (filePath: string<LocalPath>) loadedProj compilerOptions =
    asyncResult {
      try
        logger.info (
          Log.setMessage "Forced Check : {file}"
          >> Log.addContextDestructured "file" filePath
        )

        let checker = checker |> AVal.force

        let! fileInfo = forceFindOpenFileOrRead filePath
        // Don't cache for autocompletions as we really only want to cache "Opened" files.
        return! parseAndCheckFile checker fileInfo loadedProj compilerOptions false

      with e ->

        logger.warn (
          Log.setMessage "Forced Check error : {file}"
          >> Log.addContextDestructured "file" filePath
          >> Log.addExn e
        )

        return! Error(e.ToString())
    }

  let openFilesToRecentCheckedFilesResults =
    openFilesToChangesAndProjectOptions
    |> AMapAsync.mapAsyncAVal (fun _ (file, projectOptions) _ ->
      asyncAVal {
        let sourceFilePath = file.Source.FileName
        let! checker = checker
        and! selectProject = projectSelector

        let options =
          result {
            let! projectOptions = projectOptions
            let! opts = selectProject.FindProject(sourceFilePath, projectOptions)
            return opts
          }

        match options with
        | Ok x ->
          let! compilerOptions = x.FSharpProjectCompilerOptions

          let checkResults =
            match compilerOptions with
            | CompilerProjectOption.TransparentCompiler snap ->
              checker.TryGetRecentCheckResultsForFile(sourceFilePath, snap)
              |> Result.ofOption (fun () ->
                $"No recent typecheck results for {sourceFilePath}. This may be ok if the file has not been checked yet.")
            | CompilerProjectOption.BackgroundCompiler opts ->
              checker.TryGetRecentCheckResultsForFile(sourceFilePath, opts, file.Source)
              |> Result.ofOption (fun () ->
                $"No recent typecheck results for {sourceFilePath}. This may be ok if the file has not been checked yet.")

          return checkResults
        | Error e -> return Error e
      })

  let openFilesToCheckedFilesResults =
    openFilesToChangesAndProjectOptions
    |> AMapAsync.mapAsyncAVal (fun _ (info, projectOptions) ctok ->
      asyncAVal {
        let file = info.FileName
        let! checker = checker
        and! selectProject = projectSelector

        let options =
          projectOptions |> Result.bind (fun p -> selectProject.FindProject(file, p))


        match options with
        | Error e -> return Error e
        | Ok loadedProj ->
          let! snap = loadedProj.FSharpProjectCompilerOptions

          return!
            asyncResult {
              let cts = getOpenFileTokenOrDefault file
              use linkedCts = CancellationTokenSource.CreateLinkedTokenSource(ctok, cts)

              return!
                parseAndCheckFile checker info loadedProj snap true
                |> Async.withCancellation linkedCts.Token
            }

      })

  let getParseResults filePath =
    asyncAVal {
      let! allFilesParsed = allFilesParsed

      return!
        allFilesParsed
        |> AMapAsync.tryFindAndFlattenR $"No parse results found for {filePath}" filePath
    }

  let getOpenFileTypeCheckResults filePath =
    openFilesToCheckedFilesResults
    |> AMapAsync.tryFindAndFlattenR $"No check results found for {filePath}" (filePath)

  let getOpenFileRecentTypeCheckResults filePath =
    openFilesToRecentCheckedFilesResults
    |> AMapAsync.tryFindAndFlattenR
      $"No recent typecheck results for {filePath}. This may be ok if the file has not been checked yet."
      (filePath)

  let forceGetParseResults filePath = getParseResults filePath |> AsyncAVal.forceAsync


  let forceGetOpenFileRecentTypeCheckResults filePath =
    asyncResult {
      let! results = getOpenFileRecentTypeCheckResults filePath |> AsyncAVal.forceAsync
      return results
    }

  let forceGetOpenFileTypeCheckResults (filePath: string<LocalPath>) =
    getOpenFileTypeCheckResults (filePath) |> AsyncAVal.forceAsync



  let forceGetProjectOptions filePath =
    asyncAVal {
      let! projects = getProjectOptionsForFile filePath
      and! selectProject = projectSelector

      match projects with
      | Ok projects -> return selectProject.FindProject(filePath, projects)
      | Error e -> return Error e
    }
    |> AsyncAVal.forceAsync

  let forceGetFSharpProjectOptions filePath =
    forceGetProjectOptions filePath
    |> Async.map (Result.map (fun p -> AVal.force p.FSharpProjectCompilerOptions))


  let forceGetOpenFileTypeCheckResultsOrCheck file =
    async {
      match! forceGetOpenFileTypeCheckResults file with
      | Ok x -> return Ok x
      | Error _ ->
        match! forceGetProjectOptions file with
        | Ok opts ->
          let compilerOptions = AVal.force opts.FSharpProjectCompilerOptions
          return! bypassAdaptiveTypeCheck file opts compilerOptions
        | Error e -> return Error e
    }


  /// <summary>
  /// This will attempt to get typecheck results in this order
  ///
  /// 1. From our internal typecheck cache
  /// 2. From checker.TryGetRecentCheckResultsForFile
  /// 3. Failing both, will type check the file.
  ///
  /// Additionally, it will start typechecking the file in the background to force latest results on the next request.
  /// </summary>
  /// <param name="filePath">The name of the file in the project whose source to find a typecheck.</param>
  /// <returns>A Result of ParseAndCheckResults</returns>
  let forceGetOpenFileTypeCheckResultsStale (filePath: string<LocalPath>) =
    asyncAVal {
      let! (checker: FSharpCompilerServiceChecker) = checker

      let inline tryGetLastCheckResultForFile filePath =
        checker.TryGetLastCheckResultForFile(filePath)
        |> Result.ofOption (fun () ->
          $"No cached typecheck results for {filePath}. This may be ok if the file has not been checked yet.")
        |> async.Return

      return
        tryGetLastCheckResultForFile filePath
        |> AsyncResult.orElseWith (fun _ -> forceGetOpenFileRecentTypeCheckResults filePath)
        |> AsyncResult.orElseWith (fun _ -> forceGetOpenFileTypeCheckResultsOrCheck filePath)
        |> Async.map (fun r ->
          Async.Start(
            async {
              // This needs to be in a try catch as it can throw on cancellation which causes the server to crash
              try
                do!
                  forceGetOpenFileTypeCheckResults filePath
                  |> Async.Ignore<Result<ParseAndCheckResults, string>>
              with _e ->
                ()
            }
          )

          r)
    }
    |> AsyncAVal.forceAsync

  let allFilesToDeclarations =
    asyncAVal {
      let! allFilesParsed = allFilesParsed

      return
        allFilesParsed
        |> AMap.map (fun _k v -> v |> AsyncAVal.mapResult (fun p _ -> p.GetNavigationItems().Declarations))
    }

  let getAllDeclarations () =
    async {
      let! allFilesToDeclarations = allFilesToDeclarations |> AsyncAVal.forceAsync

      let! results =
        allFilesToDeclarations
        |> AMap.force
        |> HashMap.toArray
        |> Array.map (fun (k, v) ->
          async {
            let! decls = AsyncAVal.forceAsync v
            return Result.map (fun v -> k, v) decls
          })
        |> Async.parallel75

      let results = results |> Array.choose (Result.toOption)
      return results

    }

  let getDeclarations filename =
    allFilesToDeclarations
    |> AsyncAVal.bind (fun a _ ->
      AMapAsync.tryFindAndFlattenR $"Could not find getDeclarations for {filename}" filename a)

  let codeGenServer =
    { new ICodeGenerationService with
        member x.TokenizeLine(file, i) =
          asyncOption {
            let! (text) = forceFindOpenFileOrRead file |> Async.map Option.ofResult

            try
              let! line = text.Source.GetLine(Position.mkPos i 0)
              return Lexer.tokenizeLine [||] line
            with _ ->
              return! None
          }

        member x.GetSymbolAtPosition(file, pos) =
          asyncOption {
            try
              let! (text) = forceFindOpenFileOrRead file |> Async.map Option.ofResult
              let! line = tryGetLineStr pos text.Source |> Option.ofResult
              return! Lexer.getSymbol (uint32 pos.Line) (uint32 pos.Column) line SymbolLookupKind.Fuzzy [||]
            with _ ->
              return! None
          }

        member x.GetSymbolAndUseAtPositionOfKind(fileName, pos, kind) =
          asyncOption {
            let! symbol = x.GetSymbolAtPosition(fileName, pos)

            if symbol.Kind = kind then
              let! (text) = forceFindOpenFileOrRead fileName |> Async.map Option.ofResult
              let! line = tryGetLineStr pos text.Source |> Option.ofResult

              let! tyRes =
                forceGetOpenFileTypeCheckResultsOrCheck fileName |> Async.map (Option.ofResult)

              let symbolUse = tyRes.TryGetSymbolUse pos line
              return! Some(symbol, symbolUse)
            else
              return! None
          }

        member x.ParseFileInProject(file) = forceGetParseResults file |> Async.map (Option.ofResult)
    }

  let getDependentProjectsOfProjects (ps: CompilerProjectOption list) =
    async {
      let! projectSnapshot = forceLoadProjects ()

      let allDependents = System.Collections.Generic.HashSet<_>()

      let currentPass = ResizeArray()
      currentPass.AddRange(ps |> List.map (fun p -> p.ProjectFileName))

      let mutable continueAlong = true

      while continueAlong do
        // The project references of MSBuild too: a project referenced by its output DLL is not in the snapshot.
        let dependents =
          projectSnapshot
          |> Seq.filter (fun p ->
            (AVal.force p.FSharpProjectCompilerOptions).ReferencedProjectsPath
            |> Seq.exists currentPass.Contains
            || p.ProjectOptions.ReferencedProjects
               |> List.exists (fun r -> currentPass.Contains r.ProjectFileName))

        if Seq.isEmpty dependents then
          continueAlong <- false
          currentPass.Clear()
        else
          for d in dependents do
            allDependents.Add(d, AVal.force d.FSharpProjectCompilerOptions) |> ignore<bool>

          currentPass.Clear()
          currentPass.AddRange(dependents |> Seq.map (fun p -> p.ProjectFileName))

      return
        Seq.toList allDependents
        |> List.filter (fun (_, co) -> co.ProjectFileName.EndsWith(".fsproj"))
    }

  let getDeclarationLocation (symbolUse, text) =
    let getProjectOptions file =
      async {
        let! projects = getProjectOptionsForFile file |> AsyncAVal.forceAsync
        let selectProject = projectSelector |> AVal.force

        return
          projects
          |> Result.bind (fun p -> selectProject.FindProject(file, p))
          |> Result.toOption
          |> Option.map (fun project -> AVal.force project.FSharpProjectCompilerOptions)

      }

    let projectsThatContainFile file =
      async {
        let! projects = getProjectOptionsForFile file |> AsyncAVal.forceAsync
        let projects = projects |> Result.toOption |> Option.defaultValue []
        return projects |> List.map (fun p -> AVal.force p.FSharpProjectCompilerOptions)
      }

    SymbolLocation.getDeclarationLocation (
      symbolUse,
      text,
      getProjectOptions,
      projectsThatContainFile,
      getDependentProjectsOfProjects >> Async.map (List.map snd)
    )

  let symbolUseWorkspace
    (includeDeclarations: bool)
    (includeBackticks: bool)
    (errorOnFailureToFixRange: bool)
    pos
    lineStr
    text
    tyRes
    =

    // With a snapshot, FCS only searches a file whose parsed identifiers contain the name of the symbol, or the name of
    // the attribute without its suffix. But to parse a file FCS first imports all references of its project, which
    // costs a lot for a project that turns out to have no file with the name. An identifier is in the text of its file,
    // so a file without any of these names in its text has no references, and FCS is not asked.
    let namesToFind (symbol: FSharp.Compiler.Symbols.FSharpSymbol) =
      let attributeName =
        let entity =
          match symbol with
          | :? FSharp.Compiler.Symbols.FSharpMemberOrFunctionOrValue as mfv -> mfv.DeclaringEntity
          | :? FSharp.Compiler.Symbols.FSharpEntity as entity -> Some entity
          | _ -> None

        entity
        |> Option.filter (fun e ->
          e.IsAttributeType
          && e.DisplayNameCore.EndsWith("Attribute", StringComparison.Ordinal))
        |> Option.map (fun e -> e.DisplayNameCore.Substring(0, e.DisplayNameCore.Length - "Attribute".Length))

      [ symbol.DisplayNameCore; yield! Option.toList attributeName ]

    let mayContainReferences (file: string<LocalPath>) (symbol: FSharp.Compiler.Symbols.FSharpSymbol) =
      async {
        match! forceFindSourceText file with
        | Error _ -> return true
        | Ok text ->
          let text = text.String
          return namesToFind symbol |> List.exists (String.containsIdentifier text)
      }

    let findReferencesForSymbolInFile (file: string<LocalPath>, project: CompilerProjectOption, symbol) =
      async {
        let checker = checker |> AVal.force

        if File.Exists(UMX.untag file) then
          match project with
          | CompilerProjectOption.TransparentCompiler snap ->
            match! mayContainReferences file symbol with
            | false -> return Seq.empty
            | true -> return! checker.FindReferencesForSymbolInFile(file, snap, symbol)
          // `FSharpChecker.FindBackgroundReferencesInFile` only works with existing files
          | CompilerProjectOption.BackgroundCompiler opts ->
            return! checker.FindReferencesForSymbolInFile(file, opts, symbol)
        else
          // untitled script files
          match! forceGetOpenFileTypeCheckResultsStale file with
          | Error _ -> return Seq.empty
          | Ok tyRes ->
            let! ct = Async.CancellationToken

            let usages =
              tyRes.GetCheckResults.GetUsesOfSymbolInFile(symbol, cancellationToken = ct)

            return usages |> Seq.map (fun u -> u.Range)
      }

    let tryGetProjectOptionsForFsproj (file: string<LocalPath>) =
      forceGetFSharpProjectOptions file |> Async.map Option.ofResult

    Commands.symbolUseWorkspace
      getDeclarationLocation
      findReferencesForSymbolInFile
      forceFindSourceText
      tryGetProjectOptionsForFsproj
      (getAllFSharpProjectOptions >> Async.map Array.toSeq)
      includeDeclarations
      includeBackticks
      errorOnFailureToFixRange
      pos
      lineStr
      text
      tyRes


  let codefixes =

    let tryGetParseAndCheckResultsForFile filePath pos =
      asyncResult {
        let! (file) = forceFindOpenFileOrRead filePath

        let! lineStr =
          file.Source
          |> tryGetLineStr pos
          |> Result.mapError ErrorMsgUtils.formatLineLookErr
        //TODO ⮝⮝⮝ good candidate for better error model -- review!
        let! tyRes = forceGetOpenFileTypeCheckResultsOrCheck filePath
        return tyRes, lineStr, file.Source
      }

    let getRangeText fileName (range: Ionide.LanguageServerProtocol.Types.Range) =
      asyncResult {
        let! sourceText = forceFindSourceText fileName
        return! sourceText.GetText(protocolRangeToRange (UMX.untag fileName) range)
      }

    let tryFindUnionDefinitionFromPos = tryFindUnionDefinitionFromPos codeGenServer

    let getUnionPatternMatchCases tyRes pos sourceText =
      Commands.getUnionPatternMatchCases tryFindUnionDefinitionFromPos tyRes pos sourceText

    let unionCaseStubReplacements (config) () = Map.ofList [ "$1", config.UnionCaseStubGenerationBody ]


    let implementInterfaceConfig config () : ImplementInterface.Config =
      {
        ObjectIdentifier = config.InterfaceStubGenerationObjectIdentifier
        MethodBody = config.InterfaceStubGenerationMethodBody
        IndentationSize = config.IndentationSize
      }

    let recordStubReplacements config () = Map.ofList [ "$1", config.RecordStubGenerationBody ]

    let tryFindRecordDefinitionFromPos =
      RecordStubGenerator.tryFindRecordDefinitionFromPos codeGenServer

    let getRecordStub tyRes pos sourceText =
      Commands.getRecordStub (tryFindRecordDefinitionFromPos) tyRes pos sourceText

    let getLineText (sourceText: IFSACSourceText) (range: Ionide.LanguageServerProtocol.Types.Range) =
      sourceText.GetText(protocolRangeToRange (UMX.untag sourceText.FileName) range)
      |> Async.singleton

    let abstractClassStubReplacements config () =
      Map.ofList
        [
          "$objectIdent", config.AbstractClassStubGenerationObjectIdentifier
          "$methodBody", config.AbstractClassStubGenerationMethodBody
        ]

    let tryFindAbstractClassExprInBufferAtPos =
      AbstractClassStubGenerator.tryFindAbstractClassExprInBufferAtPos codeGenServer

    let writeAbstractClassStub =
      AbstractClassStubGenerator.writeAbstractClassStub codeGenServer

    let getAbstractClassStub tyRes objExprRange sourceText lineStr =
      Commands.getAbstractClassStub
        tryFindAbstractClassExprInBufferAtPos
        writeAbstractClassStub
        tyRes
        objExprRange
        sourceText
        lineStr
      |> AsyncResult.foldResult id id

    let getLanguageVersion (file: string<LocalPath>) =
      async {
        let! projectOptions = forceGetProjectOptions file

        return
          match projectOptions with
          | Ok projectOptions -> projectOptions.LanguageVersion
          | Error _ -> LanguageVersionShim.defaultLanguageVersion.Value
      }

    config
    |> AVal.map (fun config ->
      [|
        Run.ifEnabled (fun _ -> config.UnusedOpensAnalyzer) (RemoveUnusedOpens.fix forceFindSourceText)
        Run.ifEnabled
          (fun _ -> config.ResolveNamespaces)
          (ResolveNamespace.fix tryGetParseAndCheckResultsForFile Commands.getNamespaceSuggestions)
        ReplaceWithSuggestion.fix
        RemoveRedundantQualifier.fix
        Run.ifEnabled
          (fun _ -> config.UnusedDeclarationsAnalyzer)
          (RenameUnusedValue.fix tryGetParseAndCheckResultsForFile)
        AddNewKeywordToDisposableConstructorInvocation.fix tryGetParseAndCheckResultsForFile
        Run.ifEnabled
          (fun _ -> config.UnionCaseStubGeneration)
          (GenerateUnionCases.fix
            forceFindSourceText
            tryGetParseAndCheckResultsForFile
            getUnionPatternMatchCases
            (unionCaseStubReplacements config))
        ExternalSystemDiagnostics.linter
        ExternalSystemDiagnostics.analyzers
        Run.ifEnabled
          (fun _ -> config.InterfaceStubGeneration)
          (ImplementInterface.fix tryGetParseAndCheckResultsForFile (implementInterfaceConfig config))
        Run.ifEnabled
          (fun _ -> config.RecordStubGeneration)
          (GenerateRecordStub.fix tryGetParseAndCheckResultsForFile getRecordStub (recordStubReplacements config))
        Run.ifEnabled
          (fun _ -> config.AbstractClassStubGeneration)
          (GenerateAbstractClassStub.fix
            tryGetParseAndCheckResultsForFile
            getAbstractClassStub
            (abstractClassStubReplacements config))
        AddMissingEqualsToTypeDefinition.fix forceFindSourceText
        ChangePrefixNegationToInfixSubtraction.fix forceFindSourceText
        ConvertDoubleEqualsToSingleEquals.fix getRangeText
        ChangeEqualsInFieldTypeToColon.fix
        WrapExpressionInParentheses.fix
        ChangeRefCellDerefToNot.fix tryGetParseAndCheckResultsForFile
        ChangeDowncastToUpcast.fix getRangeText
        MakeDeclarationMutable.fix tryGetParseAndCheckResultsForFile forceGetFSharpProjectOptions
        UseMutationWhenValueIsMutable.fix tryGetParseAndCheckResultsForFile
        ConvertInvalidRecordToAnonRecord.fix tryGetParseAndCheckResultsForFile
        RemoveUnnecessaryReturnOrYield.fix tryGetParseAndCheckResultsForFile getLineText
        ConvertCSharpLambdaToFSharpLambda.fix tryGetParseAndCheckResultsForFile getLineText
        AddMissingFunKeyword.fix forceFindSourceText getLineText
        AddMissingWildcardOperator.fix tryGetParseAndCheckResultsForFile
        MakeOuterBindingRecursive.fix tryGetParseAndCheckResultsForFile getLineText
        AddMissingRecKeyword.fix forceFindSourceText getLineText
        ConvertBangEqualsToInequality.fix getRangeText
        ChangeDerefBangToValue.fix tryGetParseAndCheckResultsForFile
        RemoveUnusedBinding.fix tryGetParseAndCheckResultsForFile
        AddTypeToIndeterminateValue.fix tryGetParseAndCheckResultsForFile forceGetFSharpProjectOptions
        ChangeTypeOfNameToNameOf.fix tryGetParseAndCheckResultsForFile
        AddMissingInstanceMember.fix
        AddMissingXmlDocumentation.fix tryGetParseAndCheckResultsForFile
        AddExplicitTypeAnnotation.fix tryGetParseAndCheckResultsForFile
        ConvertPositionalDUToNamed.fix tryGetParseAndCheckResultsForFile
        ConvertTripleSlashCommentToXmlTaggedDoc.fix tryGetParseAndCheckResultsForFile
        GenerateXmlDocumentation.fix tryGetParseAndCheckResultsForFile
        RemoveRedundantAttributeSuffix.fix tryGetParseAndCheckResultsForFile
        Run.ifEnabled
          (fun _ -> config.AddPrivateAccessModifier)
          (AddPrivateAccessModifier.fix tryGetParseAndCheckResultsForFile symbolUseWorkspace)
        UseTripleQuotedInterpolation.fix tryGetParseAndCheckResultsForFile
        RenameParamToMatchSignature.fix tryGetParseAndCheckResultsForFile
        RemovePatternArgument.fix tryGetParseAndCheckResultsForFile
        ToInterpolatedString.fix tryGetParseAndCheckResultsForFile getLanguageVersion
        AdjustConstant.fix tryGetParseAndCheckResultsForFile
        UpdateValueInSignatureFile.fix tryGetParseAndCheckResultsForFile
        RemoveUnnecessaryParentheses.fix forceFindSourceText
        AddTypeAliasToSignatureFile.fix forceGetFSharpProjectOptions tryGetParseAndCheckResultsForFile
        UpdateTypeAbbreviationInSignatureFile.fix tryGetParseAndCheckResultsForFile
        AddBindingToSignatureFile.fix forceGetFSharpProjectOptions tryGetParseAndCheckResultsForFile
        ReplaceLambdaWithDotLambda.fix getLanguageVersion tryGetParseAndCheckResultsForFile
        IgnoreExpression.fix tryGetParseAndCheckResultsForFile
        ExprTypeMismatch.fix tryGetParseAndCheckResultsForFile
        AddMissingSeq.fix tryGetParseAndCheckResultsForFile
        IntroduceMissingBinding.fix tryGetParseAndCheckResultsForFile getLineText
        GenerateAnonRecordStub.fix tryGetParseAndCheckResultsForFile
      |])

  let forgetDocument (uri: DocumentUri) =
    async {
      let filePath = uri |> Path.FileUriToLocalPath |> Utils.normalizePath

      let doesNotExist (file: string<LocalPath>) = not (File.Exists(UMX.untag file))

      let isOutsideWorkspace (file: string<LocalPath>) =
        asyncAVal {
          let! rootPath = rootPath
          and! selectProject = projectSelector

          match rootPath with
          | None -> return true // no root workspace specified
          | Some rootPath ->
            let rec isInside (rootDir: DirectoryInfo, dirToCheck: DirectoryInfo) =
              if String.Equals(rootDir.FullName, dirToCheck.FullName, StringComparison.InvariantCultureIgnoreCase) then
                true
              else
                match dirToCheck.Parent with
                | null -> false
                | parent -> isInside (rootDir, parent)

            let rootDir = DirectoryInfo(rootPath)
            let fileDir = FileInfo(UMX.untag file).Directory

            if isInside (rootDir, fileDir) then
              return false
            else
              let! projectOptions = getProjectOptionsForFile file

              match
                projectOptions
                |> Result.bind (fun projs -> selectProject.FindProject(file, projs))
              with
              | Error _ -> return true
              | Ok projectOptions ->
                if doesNotExist (Utils.normalizePath projectOptions.ProjectFileName) then
                  return true // script file
                else
                  // issue: fs-file does never get removed from project options (-> requires reload of FSAC to register)
                  // -> don't know if file still part of project (file might have been removed from project)
                  // -> keep cache for file
                  return false
        }

        |> AsyncAVal.forceAsync

      (AVal.force checker).RemoveFileFromCache(filePath)

      transact (fun () ->
        openFiles.Remove filePath |> ignore<bool>

        match openFilesTokens.TryRemove(filePath) with
        | (true, cts) -> cancelToken filePath None cts
        | _ -> ()

        textChanges.Remove filePath |> ignore<bool>)

      // Flush changes to the adaptive system so they can remove the file from their cache
      let! _ = forceGetOpenFileTypeCheckResults filePath
      let! _ = forceGetOpenFileTypeCheckResultsStale filePath

      let! isOutsideWorkspace = isOutsideWorkspace filePath

      if doesNotExist filePath || isOutsideWorkspace then
        logger.info (
          Log.setMessage "Removing cached data for {file}."
          >> Log.addContext "file" filePath
        )

        diagnosticCollections.ClearFor(uri)
      else
        logger.info (
          Log.setMessage "File {file} exists inside workspace so diagnostics will not be cleared"
          >> Log.addContext "file" filePath
        )

      // The closed document's versions are over: a later check of the file, from disk or opened again, starts at a
      // lower one and must not count as replaced.
      analysisBatches.Forget filePath
    }

  let getDependentFilesForFile file =
    async {
      let! projects = getProjectOptionsForFile file |> AsyncAVal.forceAsync
      let projects = projects |> Result.toOption |> Option.defaultValue []

      return
        projects
        |> List.toArray
        |> Array.collect (fun proj ->
          logger.info (
            Log.setMessage "Source Files: {sourceFiles}"
            >> Log.addContextDestructured "sourceFiles" proj.SourceFilesTagged
          )

          let sourceFiles = proj.SourceFilesTagged
          let idx = sourceFiles |> Array.findIndex (fun x -> x = file)

          sourceFiles
          |> Array.splitAt idx
          |> snd
          |> Array.map (fun sourceFile -> proj, sourceFile))
        |> Array.distinct
    }



  let bypassAdaptiveAndCheckDependenciesForFile (sourceFilePath: string<LocalPath>) =
    asyncEx {
      let tags =
        [ SemanticConventions.fsac_sourceCodePath, box (UMX.untag sourceFilePath) ]

      use _ = fsacActivitySource.StartActivityForType(thisType, tags = tags)
      let! dependentFiles = getDependentFilesForFile sourceFilePath

      let! projs = getProjectOptionsForFile sourceFilePath |> AsyncAVal.forceAsync

      let projs =
        projs
        |> Result.toOption
        |> Option.defaultValue []
        |> List.map (fun x -> AVal.force x.FSharpProjectCompilerOptions)

      let! dependentProjects = projs |> getDependentProjectsOfProjects

      let dependentProjectsAndSourceFiles =
        dependentProjects
        |> List.collect (fun (proj, snap) -> snap.SourceFilesTagged |> List.map (fun sourceFile -> proj, sourceFile))
        |> List.toArray

      let innerChecks =
        Array.concat [| dependentFiles; dependentProjectsAndSourceFiles |]
        |> Array.filter (fun (_, file) ->
          let file = UMX.untag file

          file.Contains "AssemblyInfo.fs" |> not
          && file.Contains "AssemblyAttributes.fs" |> not)

      use progress = typecheckProgressReporter.BeginBatch(innerChecks.Length)
      let rootToken = sourceFilePath |> getOpenFileTokenOrDefault

      let checksToPerform =
        innerChecks
        |> Array.map (fun (proj, file) ->
          asyncEx {
            let fileToken =
              if file = sourceFilePath then
                // dont reset the token for the incoming file as it would cancel the whole operation
                CancellationToken.None
              else
                // only cancel other files
                // If we have multiple saves from separate root files we want only one to be running
                resetCancellationToken file None

            // join with the root token as well since we want to cancel the whole operation if the root files changes
            use joinedToken =
              CancellationTokenSource.CreateLinkedTokenSource(rootToken, fileToken, progress.CancellationToken)

            use _fileProgress = progress.Begin()

            try
              let! _ =
                bypassAdaptiveTypeCheck (file) (proj) (AVal.force proj.FSharpProjectCompilerOptions)
                |> Async.withCancellation joinedToken.Token

              ()
            with :? OperationCanceledException when
                fileToken.IsCancellationRequested
                && not rootToken.IsCancellationRequested
                && not progress.CancellationToken.IsCancellationRequested ->
              // if a file shows up multiple times in the list such as Microsoft.NET.Test.Sdk.Program.fs we may cancel it but we don't want to stop the whole operation for it
              ()
          })

      try
        do! checksToPerform |> Async.parallel75 |> Async.Ignore<unit array>
      with :? OperationCanceledException ->
        // The root file changed again or the user cancelled the progress report.
        logger.debug (
          Log.setMessage "Typechecking the dependent files of {file} was cancelled"
          >> Log.addContextDestructured "file" sourceFilePath
        )

    }


  member x.RootPath
    with get () = AVal.force rootPath
    and set v = transact (fun () -> rootPath.Value <- v)

  member x.Config
    with get () = AVal.force config
    and set v = transact (fun () -> config.Value <- v)

  member x.LoadAnalyzers() =
    transact
    <| fun () ->
      x.Config <- config.Value
      analyzersConfigChanges.MarkOutdated()

  member x.ClientCapabilities
    with get () = AVal.force clientCapabilities
    and set v = transact (fun () -> clientCapabilities.Value <- v)

  member x.WorkspacePaths
    with get () = AVal.force workspacePaths
    and set v = transact (fun () -> workspacePaths.Value <- v)

  member x.DiagnosticCollections = diagnosticCollections

  member x.ScriptFileProjectOptions = scriptFileProjectOptions

  member x.OpenDocument(filePath, text: string, version) =
    cancellableTask {
      if isFileOpen filePath |> AVal.force then
        return ()
      else
        // We want to try to use the file system's DateTime if available
        let file = VolatileFile.Create(sourceTextFactory.Create(filePath, text), version)

        // A workspace file keeps its diagnostics when closed; the versions they were reported for belong to the
        // closed document.
        diagnosticCollections.ReopenFor(Path.LocalPathToUri filePath)
        analysisBatches.Forget filePath
        updateOpenFiles file

        do!
          forceGetOpenFileTypeCheckResults filePath
          |> Async.Ignore<Result<ParseAndCheckResults, string>>

      return ()
    }

  member x.ChangeDocument(filePath, p: DidChangeTextDocumentParams) =
    cancellableTask {
      updateTextChanges filePath (p, DateTime.UtcNow)

      do!
        forceGetOpenFileTypeCheckResults filePath
        |> Async.Ignore<Result<ParseAndCheckResults, string>>
    }

  member x.SaveDocument(filePath: string<LocalPath>, text: string option) =
    cancellableTask {
      let file =
        option {
          let! oldFile = forceFindOpenFile filePath

          let oldFile =
            text
            |> Option.map (fun t -> sourceTextFactory.Create(oldFile.FileName, t))
            |> Option.map (oldFile.SetSource)
            |> Option.defaultValue oldFile

          return oldFile.UpdateTouched()
        }
        |> Option.defaultWith (fun () ->
          // Very unlikely to get here
          VolatileFile.Create(sourceTextFactory.Create(filePath, text.Value), 0))

      transact (fun () ->
        updateOpenFiles file
        textChanges.Remove filePath |> ignore<bool>)

      let! _ = forceGetOpenFileTypeCheckResults filePath
      do! bypassAdaptiveAndCheckDependenciesForFile filePath
    }



  member x.ForgetDocument(filePath) = forgetDocument filePath

  member x.ParseAllFiles() =
    parseAllFiles ()
    |> AsyncAVal.forceAsync
    |> Async.map (Array.choose Result.toOption)

  member x.GetOpenFileSource(filePath) = forceFindSourceText filePath

  member x.GetOpenFileOrRead(filePath) = forceFindOpenFileOrRead filePath

  member x.GetParseResults filePath = forceGetParseResults filePath

  member x.GetOpenFileTypeCheckResults(file) = forceGetOpenFileTypeCheckResults file

  member x.GetOpenFileTypeCheckResultsCached(filePath) = forceGetOpenFileTypeCheckResultsStale filePath

  member x.GetProjectOptionsForFile(filePath) = forceGetFSharpProjectOptions filePath

  member x.GetTypeCheckResultsForFile(filePath, opts) =
    bypassAdaptiveTypeCheck filePath opts (opts.FSharpProjectCompilerOptions |> AVal.force)

  member x.GetTypeCheckResultsForFile(filePath) =
    asyncResult {
      let! opts = forceGetProjectOptions filePath
      return! x.GetTypeCheckResultsForFile(filePath, opts)
    }

  member x.GetFilesToProject() = getAllFilesToProjectOptionsSelected ()

  member x.GetUsesOfSymbol(filePath, opts, symbol) = (AVal.force checker).GetUsesOfSymbol(filePath, opts, symbol)

  member x.Codefixes = codefixes |> AVal.force

  member x.GlyphToCompletionKind = glyphToCompletionKind |> AVal.force

  member x.UpdateAutocompleteItems(items: list<_ * _>) =
    transact (fun () -> autoCompleteItems.UpdateTo(HashMap.OfList(items)))

  member x.GetAutoCompleteByDeclName declName = getAutoCompleteByDeclName declName |> AVal.force

  member x.GetAutoCompleteNamespacesByDeclName declName = getAutoCompleteNamespacesByDeclName declName |> AVal.force

  member x.SymbolUseWorkspace
    (includeDeclarations, includeBackticks, errorOnFailureToFixRange, pos, lineStr, text, tyRes)
    =
    symbolUseWorkspace includeDeclarations includeBackticks errorOnFailureToFixRange pos lineStr text tyRes

  member x.GetDeclarationLocation(symbolUse, text) = getDeclarationLocation (symbolUse, text)

  member x.GetDeclarations(filename) = getDeclarations filename |> AsyncAVal.forceAsync

  member x.GetAllDeclarations() = getAllDeclarations ()

  member x.GlyphToSymbolKind = glyphToSymbolKind |> AVal.force

  member state.DiscoverTests() =

    asyncResult {
      let! projects = projectOptions |> AsyncAVal.forceAsync

      // Exit early if there are no projects present at all
      // ref https://github.com/ionide/ionide-vscode-fsharp/issues/2111
      if projects.IsEmpty then
        return []
      else

        let testProjects =
          projects.ToValueList()
          |> List.filter (TestProjectHelpers.isRunnableTestProject state.Config.EnableTestingPlatform)

        let projectsRunOn kind =
          testProjects
          |> List.filter (fun project ->
            TestServer.TestProject.getNewestRunnablePlatform state.Config.EnableTestingPlatform project = Some kind)

        let vsTestProjects = projectsRunOn TestServer.TestPlatformKind.VSTest
        let mtpProjects = projectsRunOn TestServer.TestPlatformKind.Mtp

        let testProjectBinaries = testProjects |> List.map _.TargetPath

        if testProjects |> List.isEmpty then
          let message = "No test projects found. Make sure you've restored your projects."

          do!
            lspClient.WindowShowMessage(
              {
                Type = MessageType.Error
                Message = message
              }
            )

          return! (Error message)
        elif not (testProjectBinaries |> List.exists File.Exists) then
          let message =
            "No binaries found for test projects. Make sure you've built your projects."

          do!
            lspClient.WindowShowMessage(
              {
                Type = MessageType.Error
                Message = message
              }
            )

          return! (Error message)

        let tryTestCasesToDTOs testCases =
          let projectLookup = testProjects |> Seq.map (fun p -> p.TargetPath, p) |> Map.ofSeq

          testCases
          |> List.choose (TestServer.TestItem.tryTestCaseToDTO projectLookup.TryFind)
          |> TestServer.TestHierarchy.withInferredGroupings

        let mtpNodesToDTOs (nodes: TestServer.MtpWrapper.DiscoveredNode list) =
          let projectLookup = mtpProjects |> Seq.map (fun p -> p.TargetPath, p) |> Map.ofSeq

          nodes
          |> List.groupBy fst
          |> List.collect (fun (application, nodes) ->
            match projectLookup.TryFind application with
            | Some project ->
              TestServer.TestHierarchy.ofMtpNodes project.ProjectFileName project.TargetFramework (List.map snd nodes)
            | None -> [])

        let onDiscoveryProgress (update: TestServer.VSTestWrapper.TestDiscoveryUpdate) =
          let dto =
            match update with
            | TestServer.VSTestWrapper.TestDiscoveryUpdate.Progress tests ->
              {
                Tests = tests |> tryTestCasesToDTOs |> Array.ofList
                TestLogs = [||]
              }
            | TestServer.VSTestWrapper.TestDiscoveryUpdate.LogMessage(level, message) ->
              {
                Tests = [||]
                TestLogs =
                  [|
                    {
                      Message = message
                      Level = string level
                    }
                  |]
              }


          lspClient.NotifyTestDiscoveryUpdate(dto) |> Async.RunSynchronously

        let onMtpDiscoveryProgress (update: TestServer.MtpWrapper.TestDiscoveryUpdate) =
          let dto =
            match update with
            | TestServer.MtpWrapper.TestDiscoveryUpdate.Progress nodes ->
              {
                Tests = nodes |> mtpNodesToDTOs |> Array.ofList
                TestLogs = [||]
              }
            | TestServer.MtpWrapper.TestDiscoveryUpdate.LogMessage(level, message) ->
              {
                Tests = [||]
                TestLogs =
                  [|
                    {
                      Message = message
                      Level = string level
                    }
                  |]
              }

          lspClient.NotifyTestDiscoveryUpdate(dto) |> Async.RunSynchronously

        let! testCases =
          if List.isEmpty vsTestProjects then
            asyncResult { return [] }
          else
            asyncResult {
              let! vstestBinary =
                TestServer.VSTestWrapper.tryFindVsTestFromDotnetRoot state.Config.DotNetRoot state.RootPath

              return!
                TestServer.VSTestWrapper.discoverTestsAsync
                  vstestBinary.FullName
                  onDiscoveryProgress
                  (vsTestProjects |> List.map _.TargetPath)
            }

        let! mtpNodes =
          TestServer.MtpWrapper.discoverTestsAsync onMtpDiscoveryProgress (mtpProjects |> List.map _.TargetPath)

        // An application whose discovery failed reports no nodes. It keeps the parents found
        // before, so its next run is still named as before.
        for project in mtpProjects do
          match
            mtpNodes
            |> List.filter (fun (application, _) -> application = project.TargetPath)
            |> List.map snd
          with
          | [] -> ()
          | nodes ->
            discoveredMtpParents[project.TargetPath] <-
              TestServer.TestItem.ParentNodeInfo.createLookupByMtpId
                project.ProjectFileName
                project.TargetFramework
                nodes

        let testDTOs: TestServer.TestItem list =
          (testCases |> tryTestCasesToDTOs) @ (mtpNodes |> mtpNodesToDTOs)

        return testDTOs
    }

  member state.RunTests
    (limitToProjects: FilePath list option)
    (selection: TestServer.TestRunSelection)
    (shouldDebug: bool)
    : Async<Result<TestServer.TestResult list, TestServer.TestRunError>> =
    asyncResult {
      let! projects = projectOptions |> AsyncAVal.forceAsync

      let platformOf =
        TestServer.TestProject.getNewestRunnablePlatform state.Config.EnableTestingPlatform

      let testProjects =
        projects.ToValueList()
        |> List.filter (TestProjectHelpers.isRunnableTestProject state.Config.EnableTestingPlatform)

      let filteredTestProjects =
        match limitToProjects with
        | None -> testProjects
        | Some specifiedProjects ->
          let specifiedProjectsSet = specifiedProjects |> List.map Path.GetFullPath |> set
          testProjects |> List.filter (_.ProjectFileName >> specifiedProjectsSet.Contains)

      let projectsRunOn kind =
        filteredTestProjects
        |> List.filter (fun project -> platformOf project = Some kind)

      let vsTestProjects = projectsRunOn TestServer.TestPlatformKind.VSTest
      let mtpProjects = projectsRunOn TestServer.TestPlatformKind.Mtp

      /// Finds the project an id was issued for, and checks the id can be run there.
      let resolveId (id: TestServer.ParsedTestId) =
        let invalid reason =
          Error(TestServer.TestRunError.InvalidRequest $"The test id '{TestServer.TestId.format id}' {reason}")

        let issuedFor (project: Types.ProjectOptions) =
          project.ProjectFileName = id.ProjectFilePath
          && project.TargetFramework = id.TargetFramework

        match testProjects |> List.tryFind issuedFor with
        | None -> invalid "is unknown: no test project in the workspace matches it"
        | Some _ when not (filteredTestProjects |> List.exists issuedFor) ->
          invalid "names a project outside LimitToProjects"
        | Some project ->
          match id.Target, platformOf project with
          | TestServer.TestIdTarget.VsTestCase caseId, Some TestServer.TestPlatformKind.VSTest ->
            Ok(Choice1Of2(project.TargetPath, caseId, id))
          | TestServer.TestIdTarget.MtpNode uid, Some TestServer.TestPlatformKind.Mtp ->
            Ok(Choice2Of2(project, uid, id))
          | TestServer.TestIdTarget.Group _, _ -> invalid "names a grouping; run the tests under it by their own ids"
          | _ -> invalid "names a platform its project does not run on"

      // What each platform runs is settled before anything is launched, so a request that cannot
      // be run as asked runs nothing.
      let! vsTestRun, mtpRuns, requestedMtpNodes =
        match selection with
        | TestServer.TestRunSelection.All ->
          Ok(
            VsTestRun.Sources(vsTestProjects |> List.map _.TargetPath, None),
            mtpProjects
            |> List.map (fun project -> project, TestServer.MtpWrapper.TestSelection.All),
            []
          )
        | TestServer.TestRunSelection.Filter _ when not (List.isEmpty mtpProjects) ->
          Error(
            TestServer.TestRunError.InvalidRequest
              "TestCaseFilter uses VSTest syntax and cannot select Microsoft.Testing.Platform tests. Run them by their TestIds instead."
          )
        | TestServer.TestRunSelection.Filter testCaseFilter ->
          Ok(VsTestRun.Sources(vsTestProjects |> List.map _.TargetPath, Some testCaseFilter), [], [])
        | TestServer.TestRunSelection.Ids ids ->
          ids
          |> List.traverseResultM resolveId
          |> Result.map (fun resolved ->
            let vsTestCases =
              resolved
              |> List.choose (function
                | Choice1Of2 testCase -> Some testCase
                | Choice2Of2 _ -> None)

            let mtpNodes =
              resolved
              |> List.choose (function
                | Choice2Of2 node -> Some node
                | Choice1Of2 _ -> None)

            // Each application is sent its own uids, and one with none is never launched.
            let mtpRuns =
              mtpNodes
              |> List.groupBy (fun (project, _, _) -> project.TargetPath)
              |> List.map (fun (_, nodes) ->
                let project, _, _ = List.head nodes

                project,
                nodes
                |> List.map (fun (_, uid, _) -> uid)
                |> List.distinct
                |> TestServer.MtpWrapper.TestSelection.Uids)

            VsTestRun.Cases vsTestCases,
            mtpRuns,
            mtpNodes |> List.map (fun (project, uid, id) -> project.TargetPath, uid, id))

      let projectsByBinaryPath =
        testProjects |> Seq.map (fun p -> p.TargetPath, p) |> Map.ofSeq

      let tryVSTestResultsToDTOs testCases =
        let tryTestResultToDTO
          (projectLookup: Map<string, Types.ProjectOptions>)
          (testResult: Microsoft.VisualStudio.TestPlatform.ObjectModel.TestResult)
          : TestServer.TestResult option =
          match projectLookup |> Map.tryFind testResult.TestCase.Source with
          | None -> None // this should never happen. We pass VsTest the list of executables to test, so all the possible sources should be known to us
          | Some project ->
            TestServer.TestResult.ofVsTestResult project.ProjectFileName project.TargetFramework testResult
            |> Some

        testCases |> List.choose (tryTestResultToDTO projectsByBinaryPath)

      use tokenSource = new CancellationTokenSource()

      use! _onCancel = Async.OnCancel(fun _ -> tokenSource.Cancel())

      let notify (dto: TestRunProgress) =
        Async.RunSynchronously(async { do! lspClient.NotifyTestRunUpdate(dto) }, cancellationToken = tokenSource.Token)

      let onVSTestRunProgress (runUpdate: TestServer.VSTestWrapper.TestRunUpdate) =
        let dto =
          match runUpdate with
          | TestServer.VSTestWrapper.TestRunUpdate.Progress progress ->
            {
              TestLogs = [||]
              TestResults = progress.NewTestResults |> List.ofSeq |> tryVSTestResultsToDTOs |> Array.ofSeq
              ActiveTests =
                progress.ActiveTests
                |> Seq.choose (TestServer.TestItem.tryTestCaseToDTO projectsByBinaryPath.TryFind)
                |> Array.ofSeq
            }
          | TestServer.VSTestWrapper.TestRunUpdate.LogMessage(level, message) ->
            {
              TestLogs =
                [|
                  {
                    Message = message
                    Level = string level
                  }
                |]
              TestResults = [||]
              ActiveTests = [||]
            }

        notify dto

      let onAttachDebugger (processId: int) : bool =
        let result =
          Async.RunSynchronously(lspClient.AttachDebuggerForTestRun(processId), cancellationToken = tokenSource.Token)

        match result with
        | Ok didAttach -> didAttach
        | Error err ->
          logger.warn (
            Log.setMessageI
              $"Failed to attach debugger for test run with Process Id: {processId}; Error Code: {err.Code}; Error message: {err.Message}"
          )

          false

      let mtpProjectsByBinaryPath =
        mtpRuns |> Seq.map (fun (p, _) -> p.TargetPath, p) |> Map.ofSeq

      /// A test is reported as it starts and again with its outcome. The first report is the test
      /// becoming active, the second its result.
      let mtpNodesToDTOs (nodes: TestServer.MtpWrapper.RunNode list) =
        let mapPerProject (project: Types.ProjectOptions, mtpUpdates: TestingPlatform.Client.TestNodeUpdate list) =
          let discovered =
            match discoveredMtpParents.TryGetValue project.TargetPath with
            | true, parents -> parents
            | false, _ -> Map.empty

          TestServer.MtpRunBatch.map discovered project.ProjectFileName project.TargetFramework mtpUpdates

        let updatesByProject =
          nodes
          |> List.groupBy fst
          |> List.choose (fun (testAssembly, mtpRunNodes) ->
            mtpProjectsByBinaryPath.TryFind testAssembly
            |> Option.map (fun proj -> (proj, mtpRunNodes |> List.map snd)))

        let mappedByProject = updatesByProject |> List.map mapPerProject

        let activeAll, finishedAll =
          mappedByProject |> List.collect fst, mappedByProject |> List.collect snd

        activeAll, finishedAll

      let onMtpRunProgress (runUpdate: TestServer.MtpWrapper.TestRunUpdate) =
        let dto =
          match runUpdate with
          | TestServer.MtpWrapper.TestRunUpdate.Progress nodes ->
            let active, results = mtpNodesToDTOs nodes

            {
              TestLogs = [||]
              TestResults = results |> Array.ofList
              ActiveTests = active |> Array.ofList
            }
          | TestServer.MtpWrapper.TestRunUpdate.LogMessage(level, message) ->
            {
              TestLogs =
                [|
                  {
                    Message = message
                    Level = string level
                  }
                |]
              TestResults = [||]
              ActiveTests = [||]
            }

        notify dto

      let findVsTest () =
        TestServer.VSTestWrapper.tryFindVsTestFromDotnetRoot state.Config.DotNetRoot state.RootPath
        |> Result.mapError TestServer.TestRunError.RunFailed

      // VsTest fails the run outright when it is handed no sources or no test cases, so a run
      // with nothing for it must not reach it.
      let! testResults, unresolvedVsTestIds =
        match vsTestRun with
        | VsTestRun.Sources([], _)
        | VsTestRun.Cases [] -> asyncResult { return [], [] }
        | VsTestRun.Sources(sources, testCaseFilter) ->
          asyncResult {
            let! vstestBinary = findVsTest ()

            let! results =
              TestServer.VSTestWrapper.runTestsAsync
                vstestBinary.FullName
                onVSTestRunProgress
                onAttachDebugger
                sources
                testCaseFilter
                shouldDebug

            return results, []
          }
        | VsTestRun.Cases testCases ->
          asyncResult {
            let! vstestBinary = findVsTest ()

            // VSTest runs a case only from the object its discovery returned, so the sources the
            // ids name are discovered again. That discovery is not reported to the client.
            let! discovered =
              TestServer.VSTestWrapper.discoverTestsAsync
                vstestBinary.FullName
                ignore
                (testCases |> List.map (fun (source, _, _) -> source) |> List.distinct)

            let requested =
              testCases |> List.map (fun (source, caseId, _) -> source, caseId) |> set

            let selected =
              discovered
              |> List.filter (fun testCase -> requested.Contains(testCase.Source, testCase.Id))

            let found =
              selected |> List.map (fun testCase -> testCase.Source, testCase.Id) |> set

            let! results =
              TestServer.VSTestWrapper.runTestCasesAsync
                vstestBinary.FullName
                onVSTestRunProgress
                onAttachDebugger
                selected
                shouldDebug

            let unresolved =
              testCases
              |> List.filter (fun (source, caseId, _) -> not (found.Contains(source, caseId)))
              |> List.map (fun (_, _, id) -> id)

            return results, unresolved
          }

      // An application that could not run has been reported, and its ids are warned about below.
      // The run fails only when nothing in it could run.
      let! mtpNodes =
        TestServer.MtpWrapper.runTestsWithDebuggerAsync
          onMtpRunProgress
          (if shouldDebug then Some onAttachDebugger else None)
          (mtpRuns
           |> List.map (fun (project, mtpSelection) -> project.TargetPath, mtpSelection))
        |> Async.Catch
        |> Async.map (function
          | Choice1Of2 nodes -> Ok nodes
          | Choice2Of2 _ when not (List.isEmpty testResults) -> Ok []
          | Choice2Of2 error -> Error(TestServer.TestRunError.RunFailed error.Message))

      let unresolvedMtpIds =
        let reported =
          mtpNodes
          |> List.filter (snd >> TestServer.MtpRunBatch.isRunning >> not)
          |> List.map (fun (application, node) -> application, node.Uid)
          |> set

        requestedMtpNodes
        |> List.filter (fun (application, uid, _) -> not (reported.Contains(application, uid)))
        |> List.map (fun (_, _, id) -> id)

      // A test removed or renamed since discovery has no result. Say so rather than let the id
      // go unanswered.
      match unresolvedVsTestIds @ unresolvedMtpIds with
      | [] -> ()
      | unresolved ->
        let ids = unresolved |> List.map TestServer.TestId.format |> String.concat ", "

        notify
          {
            TestLogs =
              [|
                {
                  Level = "Warning"
                  Message =
                    $"No result was reported for these test ids; the tests may have changed since discovery: {ids}"
                }
              |]
            TestResults = [||]
            ActiveTests = [||]
          }

      let resultDtos =
        (testResults |> tryVSTestResultsToDTOs) @ (mtpNodes |> mtpNodesToDTOs |> snd)

      return resultDtos
    }

  member x.CancelServerProgress(progressToken: ProgressToken) = progressLookup.Cancel progressToken


  interface IDisposable with
    member this.Dispose() =

      traceNotifications |> Option.iter (dispose)
      // Cancel also runs the callbacks registered on the token, and throws what they throw. The rest must still go.
      try
        disposed.Cancel()
      with ex ->
        logger.error (Log.setMessage "Cancelling the analysis on dispose failed" >> Log.addExn ex)

      disposables.Dispose()
