namespace FsAutoComplete.ProjectWorkspace

open System

module ProjectInputs =
  open FSharp.Data.Adaptive

  /// Own the directory watches for a workspace and release them on replacement or shutdown.
  type GlobWatchers =
    new: unit -> GlobWatchers
    interface IDisposable

  /// Track changes to a project file and the membership of its Compile globs.
  val watch: watchers: GlobWatchers -> path: string -> timestamp: DateTime -> aval<DateTime * HashSet<string>>

  /// Attach implicitly loaded F# projects to the workspace roots that reference them.
  val watchReferences:
    watchers: GlobWatchers ->
    inReloadBatch: (string -> bool) ->
    loaded: Ionide.ProjInfo.Types.ProjectOptions list ->
      (Ionide.ProjInfo.Types.ProjectOptions -> IAdaptiveValue list)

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


  /// <summary>This will create FSharpProjectSnapshots for each ProjectOptions.</summary>
  /// <param name="useBuiltProjectReferences">Reference F# projects by their output DLL, instead of their in-memory snapshot</param>
  /// <param name="inMemorySourceFiles">List of files opened in memory or by the editor</param>
  /// <param name="sourceTextFactory">Factory for retrieving ISourceText</param>
  /// <param name="loadedProjectsA">Projects that have been loaded by msbuild</param>
  /// <remarks>
  /// This allows us to create the DAG of snapshots. Various changes to parent snapshots (Source file changes, referenced assembly changes)
  /// will propagate creating new snapshots to its children.
  /// </remarks>
  /// <returns>An AMap of Project Options with an Adaptive FSharpProjectSnapshot</returns>
  val createSnapshots:
    useBuiltProjectReferences: bool ->
    inMemorySourceFiles: amap<string<LocalPath>, aval<VolatileFile>> ->
    sourceTextFactory: aval<ISourceTextFactory> ->
    loadedProjectsA: amap<string<LocalPath>, ProjectOptions> ->
      amap<string<LocalPath>, (ProjectOptions * aval<FSharpProjectSnapshot>)>
