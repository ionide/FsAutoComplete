module FsAutoComplete.Tests.SnapshotTests

open Expecto
open System.IO
open Ionide.ProjInfo
open FsAutoComplete.Utils
open FSharp.Data.Adaptive
open FsAutoComplete.Adaptive
open FsAutoComplete.ProjectWorkspace
open System
open FSharp.Compiler.Text
open Ionide.ProjInfo.ProjectLoader
open Ionide.ProjInfo.Types
open FSharp.Compiler.CodeAnalysis.ProjectSnapshot
open FSharp.Compiler.CodeAnalysis
open IcedTasks
open FSharp.UMX
open System.Threading.Tasks

module FcsRange = FSharp.Compiler.Text.Range
type FcsRange = FSharp.Compiler.Text.Range
type FcsPos = FSharp.Compiler.Text.Position

open Helpers.Expecto.ShadowedTimeouts


module Dotnet =
  let restore (projectPath: FileInfo) =
    async {
      let! cmd = Helpers.runProcess projectPath.Directory.FullName "dotnet" "restore"
      Helpers.expectExitCodeZero cmd
    }

  let restoreAll (projectPaths: FileInfo seq) =
    async { do! projectPaths |> Seq.map (fun p -> restore p) |> Async.Sequential |> Async.Ignore }

  let addPackage (projectPath: FileInfo) (packageName: string) (version: string) =
    async {
      let! cmd =
        Helpers.runProcess projectPath.Directory.FullName "dotnet" $"add package {packageName} --version {version}"

      Helpers.expectExitCodeZero cmd
    }

  let removePackage (projectPath: FileInfo) (packageName: string) =
    async {
      let! cmd =
        Helpers.runProcess projectPath.Directory.FullName "dotnet" $"remove package {packageName}"

      Helpers.expectExitCodeZero cmd
    }

module Projects =
  module Simple =
    let simpleProjectDir =
      DirectoryInfo(__SOURCE_DIRECTORY__ </> "TestCases/ProjectSnapshot/SimpleProject")

    let simpleProject = "SimpleProject.fsproj"
    let projects (srcDir: DirectoryInfo) = [ FileInfo(srcDir.FullName </> simpleProject) ]

  module MultiProjectScenario1 =
    let multiProjectScenario1Dir =
      DirectoryInfo(__SOURCE_DIRECTORY__ </> "TestCases/ProjectSnapshot/MultiProjectScenario1")

    module Console1 =
      let dir = "Console1"
      let project = "Console1.fsproj"
      let projectIn (srcDir: DirectoryInfo) = FileInfo(srcDir.FullName </> dir </> project)
      let programFile = "Program.fs"
      let programFileIn (srcDir: DirectoryInfo) = FileInfo(srcDir.FullName </> dir </> programFile)

    module Library1 =
      let dir = "Library1"
      let project = "Library1.fsproj"
      let projectIn (srcDir: DirectoryInfo) = FileInfo(srcDir.FullName </> dir </> project)
      let LibraryFile = "Library.fs"
      let libraryFileIn (srcDir: DirectoryInfo) = FileInfo(srcDir.FullName </> dir </> LibraryFile)

    let projects (srcDir: DirectoryInfo) = [ Console1.projectIn srcDir; Library1.projectIn srcDir ]

let createProjectA (projects: FileInfo seq) (loader: IWorkspaceLoader) onLoadCallback =
  let projectsA =
    projects
    |> ASet.ofSeq
    |> ASet.mapAtoAMap (fun x -> AdaptiveFile.GetLastWriteTimeUtc x.FullName)

  let loadedProjectsA =
    projectsA
    |> AMap.toAVal
    |> AVal.map (fun kvp ->
      let projects = kvp.ToKeyList()

      let loaded =
        projects |> List.map (fun p -> p.FullName) |> loader.LoadProjects |> Seq.cache

      onLoadCallback ()
      loaded |> Seq.map (fun l -> normalizePath l.ProjectFileName, l)
      // projects
      // |> List.map(fun p -> p.FullName, AVal.constant(p, loaded |> Seq.find(fun l -> l.ProjectFileName = p.FullName)))
    )
    |> AMap.ofAVal

  loadedProjectsA

let normalizeUntag = normalizePath >> UMX.untag

let awaitOutOfDate (o: amap<_, _>) =
  // The AdaptiveFile implementation uses FileSystemWatcher under the hood to watch for file changes.
  // The problem is on different operating systems the file system watcher behaves differently.
  // Our tests may run quicker than the file system watcher can pick up the changes
  // So we need to wait for a change to happen before we continue.
  // Call this after forcing `o` and before changing the file: it waits until the watcher marks `o` out of date.

  task {
    let content = o.Content
    // The time includes the change itself, such as a `dotnet add package`, which takes several seconds on CI.
    let deadline = DateTime.UtcNow.AddSeconds 30.

    while not content.OutOfDate do
      if DateTime.UtcNow > deadline then
        failwith "No file system watcher marked the adaptive map out of date within 30 seconds"

      do! Task.Delay 20

    // Some watchers report one change as several events (FSEvents on macOS). Wait until a forced value stays up to
    // date, so the test sees one state of the change, not one that a later event of the same change marks again.
    let settled = ref false

    while not settled.Value do
      if DateTime.UtcNow > deadline then
        failwith "The file system watcher kept marking the adaptive map out of date for 30 seconds"

      content |> AVal.force |> ignore
      do! Task.Delay 500
      settled.Value <- not content.OutOfDate
  }

let private testGlobChanges name check =
  testCaseAsync name
  <| async {
    use tmp = Helpers.DisposableDirectory.From Projects.Simple.simpleProjectDir
    let project = Projects.Simple.projects tmp.DirectoryInfo |> List.head
    let directory = tmp.DirectoryInfo.CreateSubdirectory("Generated").FullName
    let source = directory </> "A.fs"
    File.WriteAllText(source, "module A")

    File.WriteAllText(
      project.FullName,
      """<Project><ItemGroup><Compile Include="Generated/*.fs" /></ItemGroup></Project>"""
    )

    use watchers = new ProjectInputs.GlobWatchers()

    let inputs =
      ASet.single project.FullName
      |> ASet.mapAtoAMap (fun path -> ProjectInputs.watch watchers path DateTime.MinValue)

    let expectFiles expected =
      let _, files = AMap.force inputs |> HashMap.find project.FullName
      Expect.equal (files |> Seq.map Path.GetFileName |> Set.ofSeq) expected "Compile glob membership"

    let change action =
      async {
        let pending = awaitOutOfDate inputs
        action ()
        do! pending |> Async.AwaitTask
      }

    expectFiles (Set.singleton "A.fs")
    do! check directory change expectFiles
  }

let snapshotTests loaders toolsPath =

  testList
    "ProjectWorkspace"
    [
      testGlobChanges "Compile glob drops an atomically replaced file when deleted"
      <| fun directory change expectFiles ->
        async {
          let file = directory </> "A.fs"

          do!
            change (fun () ->
              File.WriteAllText(file + ".tmp", "module A\nlet value = 1")
              File.Move(file + ".tmp", file, true))

          expectFiles (Set.singleton "A.fs")
          do! change (fun () -> File.Delete file)
          expectFiles Set.empty
        }

      testGlobChanges "Compile glob watches new files after deleting and recreating the directory"
      <| fun directory change expectFiles ->
        async {
          do!
            change (fun () ->
              File.Delete(directory </> "A.fs")
              Directory.Delete directory)

          expectFiles Set.empty

          do!
            change (fun () ->
              Directory.CreateDirectory directory |> ignore
              File.WriteAllText(directory </> "B.fs", "module B"))

          expectFiles (Set.singleton "B.fs")
          do! change (fun () -> File.WriteAllText(directory </> "C.fs", "module C"))
          expectFiles (set [ "B.fs"; "C.fs" ])
        }

      for (loaderName, workspaceLoaderFactory) in loaders do
        testSequencedGroup loaderName
        <| testList
          $"{loaderName}"
          [
            testCaseAsync "Simple Project Load"
            <| async {
              let (loader: IWorkspaceLoader) = workspaceLoaderFactory toolsPath
              let srcDir = Projects.Simple.simpleProjectDir
              use dDir = Helpers.DisposableDirectory.From srcDir
              let projects = Projects.Simple.projects dDir.DirectoryInfo
              do! Dotnet.restoreAll projects

              let mutable loadedCalls = 0

              let loadedProjectsA =
                createProjectA projects loader (fun () -> loadedCalls <- loadedCalls + 1)

              let _loadedProjects = loadedProjectsA |> AMap.force
              Expect.equal 1 loadedCalls "Load Projects should only get called once"

              // No interaction with fsproj should not cause a reload
              let _loadedProjects = loadedProjectsA |> AMap.force

              Expect.equal
                1
                loadedCalls
                "Load Projects should only get called once after doing nothing that should trigger a reload"
            }

            testCaseAsync "Compile glob membership changes reload the project"
            <| async {
              let (loader: IWorkspaceLoader) = workspaceLoaderFactory toolsPath
              use dDir = Helpers.DisposableDirectory.From Projects.Simple.simpleProjectDir
              let project = Projects.Simple.projects dDir.DirectoryInfo |> List.head
              let dir = dDir.DirectoryInfo.CreateSubdirectory "CodeFixes"
              let added = dir.FullName </> "Added.fs"

              File.WriteAllText(
                project.FullName,
                File
                  .ReadAllText(project.FullName)
                  .Replace(
                    """<Compile Include="Program.fs" />""",
                    """<Compile Include="CodeFixes/*.fsi" />
    <Compile Include="CodeFixes\*.fs" />
    <Compile Include="Program.fs" />"""
                  )
              )

              do! Dotnet.restore project
              let mutable loads = 0

              use watchers = new ProjectInputs.GlobWatchers()

              let projects =
                ASet.single project.FullName
                |> ASet.mapAtoAMap AdaptiveFile.GetLastWriteTimeUtc
                |> AMap.mapA (ProjectInputs.watch watchers)
                |> AMap.mapWithAdditionalDependencies (fun changed ->
                  loads <- loads + 1

                  loader.LoadProjects(changed.ToKeyList())
                  |> Seq.map (fun p -> p.ProjectFileName, (p.SourceFiles, List.empty<aval<DateTime>>))
                  |> HashMap.ofSeq)

              let hasAddedFile () =
                projects
                |> AMap.force
                |> HashMap.toSeq
                |> Seq.exists (fun (_, files) ->
                  files |> List.exists (fun file -> normalizeUntag file = normalizeUntag added))

              let change action =
                async {
                  let pending = awaitOutOfDate projects
                  action ()
                  do! pending |> Async.AwaitTask
                }

              Expect.isFalse (hasAddedFile ()) "The empty glob is watched"
              do! change (fun () -> File.WriteAllText(added, "module Added"))
              Expect.isTrue (hasAddedFile ()) "Adding a source updates the file list"
              let moved = dDir.DirectoryInfo.FullName </> "Moved"
              do! change (fun () -> Directory.Move(dir.FullName, moved))
              Expect.isFalse (hasAddedFile ()) "Moving the glob directory away drops its files"
              do! change (fun () -> Directory.Move(moved, dir.FullName))
              Expect.isTrue (hasAddedFile ()) "Moving the directory back restores its files"
              let afterAdd = loads

              do!
                change (fun () ->
                  File.AppendAllText(added, "\nlet x = 1")
                  File.WriteAllText(dir.FullName </> "notes.txt", "ignored"))

              Expect.equal loads afterAdd "Content edits and unrelated files do not reload the project"
              do! change (fun () -> File.Delete added)
              Expect.isFalse (hasAddedFile ()) "Removing the last match updates the file list"
              Expect.isGreaterThan loads afterAdd "The project was reloaded"
            }

            testCaseAsync "Compile globs in a referenced project reload the workspace root"
            <| async {
              let (loader: IWorkspaceLoader) = workspaceLoaderFactory toolsPath

              use dDir =
                Helpers.DisposableDirectory.From Projects.MultiProjectScenario1.multiProjectScenario1Dir

              let app = Projects.MultiProjectScenario1.Console1.projectIn dDir.DirectoryInfo
              let library = Projects.MultiProjectScenario1.Library1.projectIn dDir.DirectoryInfo
              let dir = library.DirectoryName </> "Generated" </> "Sources"
              let added = dir </> "Added.fs"

              File.WriteAllText(
                library.FullName,
                File
                  .ReadAllText(library.FullName)
                  .Replace(
                    "</Project>",
                    """<Choose>
  <When Condition="'$(Configuration)' != 'Disabled'">
    <ItemGroup><Compile Include="Generated/Sources/*.fs" /></ItemGroup>
  </When>
</Choose>
</Project>"""
                  )
              )

              do! Dotnet.restore app
              let mutable loads = 0

              use watchers = new ProjectInputs.GlobWatchers()

              let projects =
                ASet.single app.FullName
                |> ASet.mapAtoAMap AdaptiveFile.GetLastWriteTimeUtc
                |> AMap.mapA (ProjectInputs.watch watchers)
                |> AMap.mapWithAdditionalDependencies (fun changed ->
                  loads <- loads + 1
                  let roots = changed.ToKeyList()
                  let loaded = loader.LoadProjects roots |> Seq.toList
                  let inputs = ProjectInputs.watchReferences watchers changed.ContainsKey loaded

                  loaded
                  |> Seq.map (fun p -> p.ProjectFileName, (p.SourceFiles, inputs p))
                  |> HashMap.ofSeq)

              let hasAddedFile () =
                AMap.force projects
                |> HashMap.find library.FullName
                |> List.exists (fun path -> normalizeUntag path = normalizeUntag added)

              let change action =
                async {
                  let pending = awaitOutOfDate projects
                  action ()
                  do! pending |> Async.AwaitTask
                }

              Expect.isFalse (hasAddedFile ()) "Only the app was selected and the library glob has no matches"

              do!
                change (fun () ->
                  Directory.CreateDirectory dir |> ignore
                  File.WriteAllText(added, "module Added"))

              Expect.isTrue (hasAddedFile ()) "Creating two directories and a file updates the referenced project"
              let afterAdd = loads
              do! change (fun () -> File.WriteAllText(dir </> "notes.txt", "ignored"))
              Expect.equal loads afterAdd "A non-matching library file does not reload the app"
              do! change (fun () -> File.Delete added)
              Expect.isFalse (hasAddedFile ()) "Removing the last match updates the referenced project"
            }

            testCaseAsync "Adding nuget package should cause project load"
            <| async {
              let (loader: IWorkspaceLoader) = workspaceLoaderFactory toolsPath
              let srcDir = Projects.Simple.simpleProjectDir
              use dDir = Helpers.DisposableDirectory.From srcDir
              let projects = Projects.Simple.projects dDir.DirectoryInfo
              do! Dotnet.restoreAll projects

              let mutable loadedCalls = 0

              let loadedProjectsA =
                createProjectA projects loader (fun () -> loadedCalls <- loadedCalls + 1)

              let _loadedProjects = loadedProjectsA |> AMap.force
              Expect.equal 1 loadedCalls "Loaded Projects should only get called 1 time"

              let awaitOutOfDate = awaitOutOfDate loadedProjectsA
              do! Dotnet.addPackage (projects |> List.head) "Newtonsoft.Json" "12.0.3"
              do! awaitOutOfDate |> Async.AwaitTask

              let _loadedProjects = loadedProjectsA |> AMap.force
              // At least once: `dotnet add package` changes the project file and, through the restore, the assets file, and
              // a file watcher may report those separately (FSEvents on macOS does), each change loading the project again.
              Expect.isGreaterThanOrEqual
                loadedCalls
                2
                "Load Projects should have gotten called again after adding a nuget package"
            }

            testCaseAsync "Source file index tracks linked files and project option changes"
            <| async {
              use dir =
                Helpers.DisposableDirectory.From Projects.MultiProjectScenario1.multiProjectScenario1Dir

              let app = Projects.MultiProjectScenario1.Console1.projectIn dir.DirectoryInfo
              let library = Projects.MultiProjectScenario1.Library1.projectIn dir.DirectoryInfo

              let shared =
                (Projects.MultiProjectScenario1.Library1.libraryFileIn dir.DirectoryInfo).FullName

              do! Dotnet.restore app

              let loader: IWorkspaceLoader = workspaceLoaderFactory toolsPath
              let initial = createProjectA [ app; library ] loader ignore |> AMap.force
              let appKey = normalizePath app.FullName
              let libKey = normalizePath library.FullName
              let original = initial[appKey]
              let lib = initial[libKey]

              let loaded (options: Types.ProjectOptions) : FsAutoComplete.Lsp.LoadedProject =
                {
                  ProjectOptions = options
                  LanguageVersion = FsAutoComplete.FCSPatches.LanguageVersionShim.fromOtherOptions options.OtherOptions
                  FSharpProjectCompilerOptions = AVal.custom (fun _ -> failtest "Indexing forced a compiler snapshot")
                }

              let roots = cmap [ libKey, loaded lib; appKey, loaded original ]
              let index = FsAutoComplete.Lsp.SourceFileIndex.create roots

              let check expected =
                let actual =
                  (AMap.force index).[normalizePath shared]
                  |> List.map _.ProjectOptions
                  |> List.sortBy _.ProjectFileName

                Expect.equal actual expected "Linked file exposes the latest full project options"

              let replace options = transact (fun () -> roots[appKey] <- loaded options)

              let linked =
                { original with
                    SourceFiles = shared :: original.SourceFiles
                }

              let metadata =
                { linked with
                    AllProperties = linked.AllProperties.Add("IndexTestProperty", Set.singleton "changed")
                }

              let defined =
                { metadata with
                    OtherOptions = "--define:INDEX_TEST" :: metadata.OtherOptions
                }

              check [ lib ]
              replace linked
              check [ linked; lib ]
              replace metadata
              check [ metadata; lib ]
              replace defined
              check [ defined; lib ]
              replace original
              check [ lib ]
              replace linked
              check [ linked; lib ]
              transact (fun () -> roots.Remove appKey |> ignore)
              check [ lib ]
              replace linked
              check [ linked; lib ]
            }

            testCaseAsync "Create snapshot"
            <| async {
              let (loader: IWorkspaceLoader) = workspaceLoaderFactory toolsPath
              let srcDir = Projects.Simple.simpleProjectDir

              let sourceTextFactory: FsAutoComplete.ISourceTextFactory =
                FsAutoComplete.RoslynSourceTextFactory()

              use dDir = Helpers.DisposableDirectory.From srcDir
              let projects = Projects.Simple.projects dDir.DirectoryInfo
              do! Dotnet.restoreAll projects

              let mutable loadedCalls = 0

              let loadedProjectsA =
                createProjectA projects loader (fun () -> loadedCalls <- loadedCalls + 1)


              let snaps =
                Snapshots.createSnapshots false AMap.empty (AVal.constant sourceTextFactory) loadedProjectsA

              let snapshots = snaps |> AMap.force

              let (project, (_, snapshotA)) = snapshots |> Seq.head
              let snapshot = snapshotA |> AVal.force
              Expect.equal 1 loadedCalls "Loaded Projects should only get called 1 time"

              Expect.equal
                snapshot.ProjectFileName
                (UMX.untag project)
                "Snapshot should have the same project file name as the project"

              Expect.equal
                (Seq.length snapshot.SourceFiles)
                3
                "Snapshot should have the same number of source files as the project"

              Expect.equal
                (Seq.length snapshot.ReferencedProjects)
                0
                "Snapshot should have the same number of referenced projects as the project"
            }


            testCaseAsync "Cached Adaptive Snapshot - MultiProject - Updating nothing shouldn't cause recalculation"
            <| asyncEx {
              let (loader: IWorkspaceLoader) = workspaceLoaderFactory toolsPath

              let sourceTextFactory: FsAutoComplete.ISourceTextFactory =
                FsAutoComplete.RoslynSourceTextFactory()

              use dDir =
                Helpers.DisposableDirectory.From Projects.MultiProjectScenario1.multiProjectScenario1Dir

              let projects = Projects.MultiProjectScenario1.projects dDir.DirectoryInfo
              do! Dotnet.restoreAll projects

              let mutable loadedCalls = 0

              let loadedProjectsA =
                createProjectA projects loader (fun () -> loadedCalls <- loadedCalls + 1)

              let snapsA =
                Snapshots.createSnapshots false AMap.empty (AVal.constant sourceTextFactory) loadedProjectsA

              let snapshotBefore = snapsA |> AMap.mapA (fun _ (_, v) -> v) |> AMap.force

              let snapshotAfter = snapsA |> AMap.mapA (fun _ (_, v) -> v) |> AMap.force

              let ls1 =
                snapshotBefore
                |> HashMap.find (
                  normalizePath (Projects.MultiProjectScenario1.Library1.projectIn dDir.DirectoryInfo).FullName
                )

              let ls2 =
                snapshotAfter
                |> HashMap.find (
                  normalizePath (Projects.MultiProjectScenario1.Library1.projectIn dDir.DirectoryInfo).FullName
                )

              Expect.equal ls1 ls2 "library should be the same"

              let cs1 =
                snapshotBefore
                |> HashMap.find (
                  normalizePath (Projects.MultiProjectScenario1.Console1.projectIn dDir.DirectoryInfo).FullName
                )

              let cs2 =
                snapshotAfter
                |> HashMap.find (
                  normalizePath (Projects.MultiProjectScenario1.Console1.projectIn dDir.DirectoryInfo).FullName
                )

              Expect.equal cs1 cs2 "console should be the same"
            }

            testCaseAsync "MultiProject - Built project references reference the output DLL"
            <| asyncEx {
              let (loader: IWorkspaceLoader) = workspaceLoaderFactory toolsPath

              let sourceTextFactory: FsAutoComplete.ISourceTextFactory =
                FsAutoComplete.RoslynSourceTextFactory()

              use dDir =
                Helpers.DisposableDirectory.From Projects.MultiProjectScenario1.multiProjectScenario1Dir

              let projects = Projects.MultiProjectScenario1.projects dDir.DirectoryInfo
              do! Dotnet.restoreAll projects

              let loadedProjectsA = createProjectA projects loader ignore

              let snapshots =
                Snapshots.createSnapshots true AMap.empty (AVal.constant sourceTextFactory) loadedProjectsA
                |> AMap.mapA (fun _ (_, v) -> v)
                |> AMap.force

              let console =
                snapshots
                |> HashMap.find (
                  normalizePath (Projects.MultiProjectScenario1.Console1.projectIn dDir.DirectoryInfo).FullName
                )

              match console.ReferencedProjects with
              | [ FSharpReferencedProjectSnapshot.PEReference(_, reader) ] ->
                Expect.equal
                  (Path.GetFileName reader.OutputFile)
                  "Library1.dll"
                  "Console should reference the DLL of Library1"
              | references -> failtestf "Expected one reference to the DLL of Library1, got %A" references
            }

            testCaseAsync
              "Cached Adaptive Snapshot - MultiProject - Updating Source file in Console recreates Console snapshot"
            <| asyncEx {
              let (loader: IWorkspaceLoader) = workspaceLoaderFactory toolsPath

              let sourceTextFactory: FsAutoComplete.ISourceTextFactory =
                FsAutoComplete.RoslynSourceTextFactory()

              use dDir =
                Helpers.DisposableDirectory.From Projects.MultiProjectScenario1.multiProjectScenario1Dir

              let projects = Projects.MultiProjectScenario1.projects dDir.DirectoryInfo
              do! Dotnet.restoreAll projects

              let mutable loadedCalls = 0

              let loadedProjectsA =
                createProjectA projects loader (fun () -> loadedCalls <- loadedCalls + 1)

              let snapsA =
                Snapshots.createSnapshots false AMap.empty (AVal.constant sourceTextFactory) loadedProjectsA

              let snaps = snapsA |> AMap.mapA (fun _ (_, v) -> v)


              let consoleFile =
                Projects.MultiProjectScenario1.Console1.programFileIn dDir.DirectoryInfo

              let snapshotsBefore = snaps |> AMap.force
              let awaitOutOfDate = awaitOutOfDate snaps
              do! File.WriteAllTextAsync(consoleFile.FullName, "let x = 1")
              do! awaitOutOfDate

              consoleFile.Refresh()
              let snapshotAfter = snaps |> AMap.force



              let ls1 =
                snapshotsBefore
                |> HashMap.find (
                  normalizePath (Projects.MultiProjectScenario1.Library1.projectIn dDir.DirectoryInfo).FullName
                )

              let ls2 =
                snapshotAfter
                |> HashMap.find (
                  normalizePath (Projects.MultiProjectScenario1.Library1.projectIn dDir.DirectoryInfo).FullName
                )

              Expect.equal ls1 ls2 "library should be the same"

              let cs1 =
                snapshotsBefore
                |> HashMap.find (
                  normalizePath (Projects.MultiProjectScenario1.Console1.projectIn dDir.DirectoryInfo).FullName
                )

              let cs2 =
                snapshotAfter
                |> HashMap.find (
                  normalizePath (Projects.MultiProjectScenario1.Console1.projectIn dDir.DirectoryInfo).FullName
                )

              Expect.equal cs1.ProjectFileName cs2.ProjectFileName "Project file name should be the same"
              Expect.equal cs1.ProjectId cs2.ProjectId "Project Id name should be the same"
              Expect.equal cs1.SourceFiles.Length 3 "Source files length should be 3"
              Expect.equal cs1.SourceFiles.Length cs2.SourceFiles.Length "Source files length should be the same"

              Expect.equal
                cs1.ReferencedProjects.Length
                cs2.ReferencedProjects.Length
                "Referenced projects length should be the same"

              Expect.equal cs1.ReferencedProjects.Length 1 "Referenced projects length should be 1"

              let refLib1 =
                cs1.ReferencedProjects
                |> Seq.tryPick (fun x ->
                  match x with
                  | FSharpReferencedProjectSnapshot.FSharpReference(_, x) -> Some x
                  | _ -> None)
                |> Option.get

              Expect.equal refLib1 ls1 "Referenced library should be the same as library snapshot"

              let refLib2 =
                cs2.ReferencedProjects
                |> Seq.tryPick (fun x ->
                  match x with
                  | FSharpReferencedProjectSnapshot.FSharpReference(_, x) -> Some x
                  | _ -> None)
                |> Option.get

              Expect.equal refLib2 ls2 "Referenced library should be the same as library snapshot"

              Expect.equal
                refLib1
                refLib2
                "Referenced library in both snapshots should be the same as library did not change in this test"

              Expect.notEqual cs1.Stamp cs2.Stamp "Stamp should not be the same"
            }

            testCaseAsync
              "Cached Adaptive Snapshot - MultiProject - Updating Source file in Library recreates Library and Console snapshot"
            <| asyncEx {
              let (loader: IWorkspaceLoader) = workspaceLoaderFactory toolsPath

              let sourceTextFactory: FsAutoComplete.ISourceTextFactory =
                FsAutoComplete.RoslynSourceTextFactory()

              use dDir =
                Helpers.DisposableDirectory.From Projects.MultiProjectScenario1.multiProjectScenario1Dir

              let projects = Projects.MultiProjectScenario1.projects dDir.DirectoryInfo
              do! Dotnet.restoreAll projects

              let mutable loadedCalls = 0

              let loadedProjectsA =
                createProjectA projects loader (fun () -> loadedCalls <- loadedCalls + 1)

              let snapsA =
                Snapshots.createSnapshots false AMap.empty (AVal.constant sourceTextFactory) loadedProjectsA

              let snaps = snapsA |> AMap.mapA (fun _ (_, v) -> v)


              let libraryFile =
                Projects.MultiProjectScenario1.Library1.libraryFileIn dDir.DirectoryInfo

              let snapshotBefore = snaps |> AMap.force
              let awaitOutOfDate = awaitOutOfDate snaps
              do! File.WriteAllTextAsync(libraryFile.FullName, "let x = 1")
              do! awaitOutOfDate

              libraryFile.Refresh()

              let snapshotAfter = snaps |> AMap.force

              let libBefore =
                snapshotBefore
                |> HashMap.find (
                  normalizePath (Projects.MultiProjectScenario1.Library1.projectIn dDir.DirectoryInfo).FullName
                )

              let libAfter =
                snapshotAfter
                |> HashMap.find (
                  normalizePath (Projects.MultiProjectScenario1.Library1.projectIn dDir.DirectoryInfo).FullName
                )

              Expect.notEqual libBefore libAfter "library should not be the same"
              Expect.equal libBefore.ProjectFileName libAfter.ProjectFileName "Project file name should be the same"
              Expect.equal libBefore.ProjectId libAfter.ProjectId "Project Id name should be the same"
              Expect.equal libBefore.SourceFiles.Length 3 "Source files length should be 3"

              Expect.equal
                libBefore.SourceFiles.Length
                libAfter.SourceFiles.Length
                "Source files length should be the same"

              let ls1File =
                libBefore.SourceFiles
                |> Seq.find (fun x -> x.FileName = normalizeUntag libraryFile.FullName)

              let ls2File =
                libAfter.SourceFiles
                |> Seq.find (fun x -> x.FileName = normalizeUntag libraryFile.FullName)

              Expect.notEqual ls1File.Version ls2File.Version "Library source file version should not be the same"

              Expect.equal
                libBefore.ReferencedProjects.Length
                libAfter.ReferencedProjects.Length
                "Referenced projects length should be the same"

              Expect.equal libBefore.ReferencedProjects.Length 0 "Referenced projects length should be 0"
              Expect.notEqual libBefore.Stamp libAfter.Stamp "Stamp should not be the same"

              let consoleBefore =
                snapshotBefore
                |> HashMap.find (
                  normalizePath (Projects.MultiProjectScenario1.Console1.projectIn dDir.DirectoryInfo).FullName
                )

              let consoleAfter =
                snapshotAfter
                |> HashMap.find (
                  normalizePath (Projects.MultiProjectScenario1.Console1.projectIn dDir.DirectoryInfo).FullName
                )

              Expect.equal
                consoleBefore.ProjectFileName
                consoleAfter.ProjectFileName
                "Project file name should be the same"

              Expect.equal consoleBefore.ProjectId consoleAfter.ProjectId "Project Id name should be the same"
              Expect.equal consoleBefore.SourceFiles.Length 3 "Source files length should be 3"

              Expect.equal
                consoleBefore.SourceFiles.Length
                consoleAfter.SourceFiles.Length
                "Source files length should be the same"

              let consoleFile =
                Projects.MultiProjectScenario1.Console1.programFileIn dDir.DirectoryInfo

              let cs1File =
                consoleBefore.SourceFiles
                |> Seq.find (fun x -> x.FileName = normalizeUntag consoleFile.FullName)

              let cs2File =
                consoleAfter.SourceFiles
                |> Seq.find (fun x -> x.FileName = normalizeUntag consoleFile.FullName)

              Expect.equal cs1File.Version cs2File.Version "Console source file version should be the same"

              Expect.equal
                consoleBefore.ReferencedProjects.Length
                consoleAfter.ReferencedProjects.Length
                "Referenced projects length should be the same"

              Expect.equal consoleBefore.ReferencedProjects.Length 1 "Referenced projects length should be 1"

              let refLib1 =
                consoleBefore.ReferencedProjects
                |> Seq.tryPick (fun x ->
                  match x with
                  | FSharpReferencedProjectSnapshot.FSharpReference(_, x) -> Some x
                  | _ -> None)
                |> Option.get

              Expect.equal refLib1 libBefore "Referenced library should be the same as library snapshot"

              let refLib2 =
                consoleAfter.ReferencedProjects
                |> Seq.tryPick (fun x ->
                  match x with
                  | FSharpReferencedProjectSnapshot.FSharpReference(_, x) -> Some x
                  | _ -> None)
                |> Option.get

              Expect.equal refLib2 libAfter "Referenced library should be the same as library snapshot"

              Expect.notEqual
                refLib1
                refLib2
                "Referenced library from different snapshot should not be the same as library source file changed"

              Expect.notEqual consoleBefore.Stamp consoleAfter.Stamp "Stamp should not be the same"

            }

            (*
        Depending on the tree structure of the project, certain things will cause a reload of the project
        and certain certain things will only cause a snapshot to be updated.

        Also depending on the structure and update only subgraphs should change and not the entire graph.
        We need to reason about each scenario below and create multiple tests for them based on different structures.

        Also performance of bigger project graphs should be tested.
      *)

            // Add Project
            // - Should cause a project reload
            // Delete project
            // - Should cause a project reload
            // Rename Project
            // - Should practically be "Delete" then "Add"
            // - Unsure how this works with regards to updating all references to the project in other projects or solution files
            // Move project
            // - Should practically be "Delete" then "Add"
            // - Unsure how this works with regards to updating all references to the project in other projects or solution files

            // Add file
            // - Should cause a project reload as this is a project file change
            // Delete file
            // - Should cause a project reload as this is a project file change
            // Rename file
            // - Should practically be "Delete" then "Add"
            // Move file order
            // - Should practically be "Delete" then "Add"
            // Update file
            // - Should cause a snapshot update and all depending snapshots but not a project reload

            // Add package
            // - Should cause a project reload
            // Remove package
            // - Should cause a project reload
            // Update package
            // - Should cause a project reload

            // Add reference
            // - Should cause a project reload
            // Remove reference
            // - Should cause a project reload
            // Build referenced project that isn't fsproj
            // - Probably should only cause a snapshot update but might depend on what was done the csproj as well
          ]
    ]
