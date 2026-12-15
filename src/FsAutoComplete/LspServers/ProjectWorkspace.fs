namespace FsAutoComplete.ProjectWorkspace

open System
open FsAutoComplete.Telemetry
open FsAutoComplete.Utils.Tracing

module ProjectInputs =
  open System.IO
  open System.Xml.Linq
  open System.Reactive.Disposables
  open Ionide.ProjInfo.Types
  open FsAutoComplete.Utils
  open FSharp.Data.Adaptive

  // SourceFiles contains expanded paths, so it cannot tell us where to watch
  // when a Compile glob has no matches. Only handle literal directories and
  // filename patterns here. Do not guess at MSBuild expressions or recurse.
  let private compileGlobs (path: string) =
    try
      let root = Path.GetDirectoryName path
      use stream = File.OpenRead path
      let project = XDocument.Load stream
      let ns = project.Root.Name.Namespace
      let wildcards = [| '*'; '?' |]

      let splitOptions =
        StringSplitOptions.TrimEntries ||| StringSplitOptions.RemoveEmptyEntries

      let isGlob (spec: string) =
        (Path.GetFileName spec).IndexOfAny wildcards >= 0
        && (Path.GetDirectoryName spec).IndexOfAny wildcards < 0
        && not (spec.Contains("$(") || spec.Contains("@(") || spec.Contains("%("))

      [
        for item in project.Descendants(ns + "Compile") do
          let includes = item.Attribute(XName.Get "Include")

          if not (isNull includes) && (item.Ancestors(ns + "Target") |> Seq.isEmpty) then
            for spec in includes.Value.Split(';', splitOptions) do
              let spec = spec.Replace('\\', '/')

              if isGlob spec then
                Path.GetFullPath(Path.Combine(root, Path.GetDirectoryName spec)), Path.GetFileName spec
      ]
      |> List.groupBy fst
      |> List.map (fun (directory, globs) -> directory, globs |> List.map snd |> Set.ofList)
    with
    | :? IOException
    | :? UnauthorizedAccessException
    | :? System.Xml.XmlException
    | :? ArgumentException -> [] // Leave reporting invalid projects to the workspace loader.

  // A rename over an existing file can look like a second add. Use notifications
  // only to invalidate the snapshot; the directory is the source of membership.
  let private watchDirectory (lifetime: CompositeDisposable) (directory: string) =
    let current = new SerialDisposable()
    lifetime.Add current
    let directoryChanges = cval 0
    let invalidate (changes: cval<int>) = transact (fun () -> changes.Value <- changes.Value + 1)

    directoryChanges
    |> AVal.bind (fun _ ->
      let watches = new CompositeDisposable()

      let watch path filter notify changes =
        let watcher = new FileSystemWatcher(path, filter, NotifyFilter = notify)
        watches.Add watcher
        watcher.Created.Add(fun _ -> invalidate changes)
        watcher.Deleted.Add(fun _ -> invalidate changes)
        watcher.Renamed.Add(fun _ -> invalidate changes)
        watcher.Error.Add(fun _ -> invalidate directoryChanges)
        watcher.EnableRaisingEvents <- true

      // The watcher inside a deleted directory cannot see its replacement.
      // Rebind from the nearest existing parent, even if the path is identical.
      let rec watchEntry (dir: DirectoryInfo) =
        match dir.Parent with
        | null -> ()
        | parent when parent.Exists -> watch parent.FullName dir.Name NotifyFilters.DirectoryName directoryChanges
        | parent -> watchEntry parent

      let files =
        try
          watchEntry (DirectoryInfo directory)

          if Directory.Exists directory then
            let changes = cval 0
            watch directory "*" NotifyFilters.FileName changes

            changes
            |> AVal.map (fun _ ->
              try
                Directory.GetFiles directory
              with
              | :? IOException
              | :? UnauthorizedAccessException -> [||])
          else
            AVal.constant [||]
        with
        | :? IOException
        | :? UnauthorizedAccessException
        | :? ArgumentException -> AVal.constant [||]

      current.Disposable <- watches
      files)

  // Share a directory watch across the workspace's roots and their references.
  type GlobWatchers() =
    let lifetime = new CompositeDisposable()
    let directories = Collections.Generic.Dictionary<string, aval<string array>>()

    member _.Files directory =
      lock directories (fun () ->
        match directories.TryGetValue directory with
        | true, files -> files
        | false, _ ->
          let files = watchDirectory lifetime directory
          directories.Add(directory, files)
          files)

    interface IDisposable with
      member _.Dispose() = lifetime.Dispose()

  let watch (watchers: GlobWatchers) (path: string) (timestamp: DateTime) =
    let matches (patterns: Set<string>) (file: string) =
      let name = Path.GetFileName file

      patterns
      |> Set.exists (fun pattern -> Enumeration.FileSystemName.MatchesSimpleExpression(pattern, name))

    let inputs =
      compileGlobs path
      |> List.map (fun (directory, patterns) -> watchers.Files directory, patterns)

    if inputs.IsEmpty then
      AVal.constant (timestamp, HashSet.empty)
    else
      AVal.custom (fun token ->
        let names =
          inputs
          |> Seq.collect (fun (files, patterns) -> files.GetValue token |> Seq.filter (matches patterns))
          |> HashSet.ofSeq

        timestamp, names)

  // Only the workspace roots are inputs of the adaptive map. Attach each
  // implicit project's inputs to the root that loaded it, using the graph
  // already evaluated by MSBuild rather than parsing ProjectReference items.
  let watchReferences watchers (inReloadBatch: string -> bool) (loaded: ProjectOptions list) =
    let references =
      loaded
      |> Seq.choose (fun p ->
        let path = normalizePath p.ProjectFileName

        if
          inReloadBatch p.ProjectFileName
          || not (p.ProjectFileName.EndsWith(".fsproj", StringComparison.OrdinalIgnoreCase))
        then
          None
        else
          let inputs =
            AdaptiveFile.GetLastWriteTimeUtc p.ProjectFileName
            |> AVal.bind (watch watchers p.ProjectFileName)

          Some(path, (p, inputs :> IAdaptiveValue)))
      |> HashMap.ofSeq

    fun (root: ProjectOptions) ->
      let visited = Collections.Generic.HashSet<_>()

      let rec visit (p: ProjectOptions) =
        [
          for reference in p.ReferencedProjects do
            let path = normalizePath reference.ProjectFileName

            match HashMap.tryFind path references with
            | Some(project, inputs) when visited.Add path ->
              yield inputs
              yield! visit project
            | _ -> ()
        ]

      if references.IsEmpty || not (inReloadBatch root.ProjectFileName) then
        []
      else
        visit root

module Snapshots =
  open System
  open FsAutoComplete
  open System.Threading
  open FSharp.UMX
  open System.Threading.Tasks
  open Ionide.ProjInfo.Types
  open FSharp.Compiler.CodeAnalysis.ProjectSnapshot
  open System.IO
  open FSharp.Compiler.CodeAnalysis
  open FSharp.Data.Adaptive
  open FSharp.Compiler.Text
  open FsAutoComplete.Adaptive
  open Ionide.ProjInfo.Logging
  open System.Collections.Generic

  let rec logger = LogProvider.getLoggerByQuotation <@ logger @>

  let private loadFromDotnetDll (p: ProjectOptions) : FSharpReferencedProjectSnapshot =
    /// because only a successful compilation will be written to a DLL, we can rely on
    /// the file metadata for things like write times
    let projectFile = FileInfo p.TargetPath

    let getStamp () =
      projectFile.Refresh()
      projectFile.LastWriteTimeUtc

    let getStream (_ctok: System.Threading.CancellationToken) =
      try
        File.openFileStreamForReadingAsync (normalizePath p.TargetPath) :> Stream
        |> Some
      with _ ->
        None

    let delayedReader = DelayedILModuleReader(p.TargetPath, getStream)

    ProjectSnapshot.FSharpReferencedProjectSnapshot.PEReference(getStamp, delayedReader)

  let makeAdaptiveFCSSnapshot
    projectFileName
    outputFileName
    projectId
    sourceFiles
    referencePaths
    otherOptions
    referencedProjects
    isIncompleteTypeCheckEnvironment
    useScriptResolutionRules
    loadTime
    unresolvedReferences
    originalLoadReferences
    =
    aval {
      // If any of these change, it will create a new snapshot.
      // And if any of the snapshots in the referencedProjects change, it will create a new snapshot for them as well.
      let! projectFileName = projectFileName
      and! outputFileName = outputFileName
      and! projectId = projectId
      and! sourceFiles = sourceFiles
      and! referencePaths = referencePaths
      and! otherOptions = otherOptions
      and! referencedProjects = referencedProjects
      and! isIncompleteTypeCheckEnvironment = isIncompleteTypeCheckEnvironment
      and! useScriptResolutionRules = useScriptResolutionRules
      and! loadTime = loadTime
      and! unresolvedReferences = unresolvedReferences
      and! originalLoadReferences = originalLoadReferences
      // Always use a new stamp for a new snapshot
      let stamp = DateTime.UtcNow.Ticks

      logger.debug (
        Log.setMessage "Creating FCS snapshot {projectFileName} {stamp}"
        >> Log.addContextDestructured "projectFileName" projectFileName
        >> Log.addContextDestructured "stamp" stamp
      )

      return
        FSharpProjectSnapshot.Create(
          projectFileName,
          outputFileName,
          projectId,
          sourceFiles,
          referencePaths,
          otherOptions,
          referencedProjects,
          isIncompleteTypeCheckEnvironment,
          useScriptResolutionRules,
          loadTime,
          unresolvedReferences,
          originalLoadReferences,
          Some stamp
        )
    }

  let makeAdaptiveFCSSnapshot2
    projectFileName
    outputFileName
    projectId
    (sourceFiles: alist<aval<FSharpFileSnapshot>>)
    (referencePaths: aset<aval<ReferenceOnDisk>>)
    (otherOptions: aset<aval<string>>)
    (referencedProjects: aset<aval<FSharpReferencedProjectSnapshot>>)
    isIncompleteTypeCheckEnvironment
    useScriptResolutionRules
    loadTime
    unresolvedReferences
    originalLoadReferences
    =
    let flattenASet (s: aset<aval<'a>>) = s |> ASet.mapA id |> ASet.toAVal |> AVal.map HashSet.toList
    let flattenAList (s: alist<aval<'a>>) = s |> AList.mapA id |> AList.toAVal |> AVal.map IndexList.toList

    makeAdaptiveFCSSnapshot
      projectFileName
      outputFileName
      projectId
      (flattenAList sourceFiles)
      (flattenASet referencePaths)
      (flattenASet otherOptions)
      (flattenASet referencedProjects)
      isIncompleteTypeCheckEnvironment
      useScriptResolutionRules
      loadTime
      unresolvedReferences
      originalLoadReferences

  let private createFSharpFileSnapshotOnDisk
    (sourceTextFactory: aval<ISourceTextFactory>)
    (sourceFilePath: string<LocalPath>)
    =
    aval {
      let file = UMX.untag sourceFilePath
      // Useful as files may change from an external process, like a git pull, code generation or a save from another editor
      // So we'll want to do typechecks when the file changes on disk
      let! writeTime = AdaptiveFile.getLastWriteTimeUtcEnsureDir file
      and! sourceTextFactory = sourceTextFactory

      let getSource () =
        task {
          let! sourceText =
            SourceTextFactory.readFile sourceFilePath sourceTextFactory CancellationToken.None

          return sourceText :> ISourceTextNew
        }

      return ProjectSnapshot.FSharpFileSnapshot.Create(file, string writeTime.Ticks, getSource)
    }

  let private createFSharpFileSnapshotInMemory (v: VolatileFile) =
    let file = UMX.untag v.FileName
    // Use LastTouched instead of Version because we're using that in the onDisk version
    // it's useful for keeping the cache consistent in FCS so when someone opens a file we don't need to re-issue type-checks
    let version = v.LastTouched.Ticks
    let getSource () = v.Source :> ISourceTextNew |> Task.FromResult

    ProjectSnapshot.FSharpFileSnapshot.Create(file, string version, getSource)

  let private createReferenceOnDisk path : aval<ProjectSnapshot.ReferenceOnDisk> =
    aval {
      let! lastModified = AdaptiveFile.getLastWriteTimeUtcEnsureDir path

      return
        {
          LastModified = lastModified
          Path = path
        }
    }

  let private createReferencedProjectsFSharpReference projectOutputFile (snapshot: aval<FSharpProjectSnapshot>) =
    aval {
      let! projectOutputFile = projectOutputFile
      and! snapshot = snapshot
      return FSharpReferencedProjectSnapshot.FSharpReference(projectOutputFile, snapshot)
    }

  let rec private createReferences
    (useBuiltProjectReferences: bool)
    (cachedSnapshots)
    (inMemorySourceFiles: amap<string<LocalPath>, aval<VolatileFile>>)
    (sourceTextFactory: aval<ISourceTextFactory>)
    (loadedProjectsA: amap<string<LocalPath>, ProjectOptions>)
    (project: ProjectOptions)
    =
    let tags = seq { "projectFileName", box project.ProjectFileName }
    use _span = fsacActivitySource.StartActivityForFunc(tags = tags)

    logger.debug (
      Log.setMessage "Creating references for {projectFileName}"
      >> Log.addContextDestructured "projectFileName" project.ProjectFileName
    )

    loadedProjectsA
    |> AMap.choose (fun localPath proj ->
      let loadedProjectNotReferenced =
        project.ReferencedProjects
        |> List.exists (fun x -> normalizePath x.ProjectFileName = localPath)
        |> not

      if loadedProjectNotReferenced then
        None
      else if proj.ProjectFileName.EndsWith ".fsproj" && not useBuiltProjectReferences then

        let resolvedTargetPath =
          aval {
            let! _ = AdaptiveFile.getLastWriteTimeUtcEnsureDir proj.ResolvedTargetPath
            return proj.ResolvedTargetPath
          }

        proj
        |> optionsToSnapshot
          cachedSnapshots
          inMemorySourceFiles
          sourceTextFactory
          (createReferences
            useBuiltProjectReferences
            cachedSnapshots
            inMemorySourceFiles
            sourceTextFactory
            loadedProjectsA)
        |> createReferencedProjectsFSharpReference resolvedTargetPath
        |> Some

      else
        // TODO: Find if this needs to be adaptive or if `getStamp` in a PEReference will be enough to break thru the caching in FCS
        loadFromDotnetDll proj |> AVal.constant |> Some)
    |> AMap.toASetValues

  /// <summary>Creates a snapshot from a Project, using the already created snapshots it possible.</summary>
  and private optionsToSnapshot
    (cachedSnapshots: Dictionary<_, _>)
    (inMemorySourceFiles: amap<_, aval<VolatileFile>>)
    (sourceTextFactory: aval<ISourceTextFactory>)
    (mapReferences: ProjectOptions -> aset<aval<FSharpReferencedProjectSnapshot>>)
    (project: ProjectOptions)
    =
    let normPath = Utils.normalizePath project.ProjectFileName
    let tags = seq { "projectFileName", box project.ProjectFileName }
    use span = fsacActivitySource.StartActivityForFunc(tags = tags)

    match cachedSnapshots.TryGetValue normPath with
    | true, snapshot ->
      span.SetTagSafe("cachehit", true) |> ignore

      logger.debug (
        Log.setMessage "optionsToSnapshot - Cache hit - {projectFileName}"
        >> Log.addContextDestructured "projectFileName" project.ProjectFileName
      )

      snapshot
    | _ ->
      logger.debug (
        Log.setMessage "optionsToSnapshot - Cache miss - {projectFileName}"
        >> Log.addContextDestructured "projectFileName" project.ProjectFileName
      )

      let projectName = AVal.constant project.ProjectFileName

      let outputFileName =
        project.OtherOptions
        |> Seq.tryFind (fun (x: string) -> x.StartsWith("-o:"))
        |> Option.map (fun x -> x.Substring(3))
        |> AVal.constant

      let projectId = AVal.constant project.ProjectId


      let sourceFiles = // alist because order matters for the F# Compiler
        project.SourceFiles
        |> AList.ofList
        |> AList.map (fun sourcePath ->
          let sourcePath = Utils.normalizePath sourcePath

          aval {
            // prefer in-memory files over on-disk files
            match! inMemorySourceFiles |> AMap.tryFind sourcePath with
            | Some volatileFile -> return! volatileFile |> AVal.map createFSharpFileSnapshotInMemory
            | None -> return! createFSharpFileSnapshotOnDisk sourceTextFactory sourcePath
          })

      let references = project.OtherOptions |> List.filter (fun x -> x.StartsWith("-r:"))

      let otherOptions = project.OtherOptions |> ASet.ofList |> ASet.map (AVal.constant)

      let referencePaths =
        references
        |> ASet.ofList
        |> ASet.map (fun referencePath ->
          referencePath.Substring(3) // remove "-r:"
          |> createReferenceOnDisk)

      let referencedProjects = mapReferences project
      let isIncompleteTypeCheckEnvironment = AVal.constant false
      let useScriptResolutionRules = AVal.constant false
      let loadTime = AVal.constant project.LoadTime
      let unresolvedReferences = AVal.constant None
      let originalLoadReferences = AVal.constant []

      let snap =
        makeAdaptiveFCSSnapshot2
          projectName
          outputFileName
          projectId
          sourceFiles
          referencePaths
          otherOptions
          referencedProjects
          isIncompleteTypeCheckEnvironment
          useScriptResolutionRules
          loadTime
          unresolvedReferences
          originalLoadReferences

      cachedSnapshots.Add(normPath, snap)

      snap


  let createSnapshots
    (useBuiltProjectReferences: bool)
    (inMemorySourceFiles: amap<string<LocalPath>, aval<VolatileFile>>)
    (sourceTextFactory: aval<ISourceTextFactory>)
    (loadedProjectsA: amap<string<LocalPath>, ProjectOptions>)
    =
    loadedProjectsA
    |> AMap.filter (fun k _ -> (UMX.untag k).EndsWith ".fsproj")
    |> AMap.toAVal
    |> AVal.map (fun ps ->
      let cachedSnapshots = Dictionary<_, _>()

      let mapReferences =
        createReferences
          useBuiltProjectReferences
          cachedSnapshots
          inMemorySourceFiles
          sourceTextFactory
          loadedProjectsA

      let optionsToSnapshot =
        optionsToSnapshot cachedSnapshots inMemorySourceFiles sourceTextFactory mapReferences

      ps |> HashMap.map (fun _ v -> v, optionsToSnapshot v))
    |> AMap.ofAVal
