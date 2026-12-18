# Changelog

## [0.88.3] - 2026-12-17

### Changed

- [Reuse project hashes when indexing workspace source files](https://github.com/ionide/FsAutoComplete/pull/1574) - The index of source files to projects hashes each project once, instead of once per source file. In a workspace of 121 projects, building the index took 367 ms instead of 3,127 ms and allocated 641 MiB instead of 7,045 MiB. (thanks @1eyewonder!)

## [0.88.2] - 2026-12-16

### Fixed

- [Show documentation for symbols defined in the open file](https://github.com/ionide/FsAutoComplete/pull/1573) - "Open the documentation" showed a doc comment error instead of the signature and the comment. A symbol without a doc comment no longer shows a "Description" heading with nothing below it. (closes [#1572](https://github.com/ionide/FsAutoComplete/issues/1572))

## [0.88.1] - 2026-12-15

### Fixed

- [Adding or removing a file that matches a `Compile` glob reloads the project](https://github.com/ionide/FsAutoComplete/pull/1571) - With `<Compile Include="CodeFixes/*.fs" />`, the list of source files stayed the same until the project file was touched. This also works for globs in referenced projects. Recursive globs (`**`) and globs with MSBuild expressions are not watched. (thanks @xgbtxy!)

## [0.88.0] - 2026-12-14

### Added

- [Test Explorer support for Microsoft.Testing.Platform](https://github.com/ionide/FsAutoComplete/pull/1552) - Test projects that run on Microsoft.Testing.Platform can be discovered, run and debugged from the test explorer, next to VSTest projects. The support is experimental and off by default: turn it on with the `FSharp.enableTestingPlatform` setting. A test's `DisplayName` is now its name below its parent for every framework and runner, so xUnit and Expecto tests no longer show their full names. (thanks @shayanhabibi and @farlee2121!)

## [0.87.0] - 2026-11-16

### Changed

- *Breaking*: [Update FSharp.Compiler.Service to `43.13.404`, FSharp.Core to `10.1.404`, FSharp.Analyzers.SDK to `0.43.0`, Ionide.Analyzers to `0.22.0`, and Ionide.ProjInfo to `0.76.0`](https://github.com/ionide/FsAutoComplete/pull/1569). FSAC loads only analyzers built against FSharp.Analyzers.SDK 0.43. FCS 43.13 supports only F# 8.0 and later, and adds record type and expression spreads (F# 11, `--langversion:11.0`). The record stub generator does not offer stubs for a record expression with a spread. Checkout the FSharp.Analyzers.SDK [0.43.0 release notes](https://github.com/ionide/FSharp.Analyzers.SDK/releases/tag/v0.43.0) for details. (thanks @TheAngryByrd!)
- Update FSharp.Analyzers.SDK to `0.42.0`. Analyzers that walk the typed tree with `TASTCollecting.walkTast` share one converted tree per file, so each analyzer no longer converts it again. FSAC loads only analyzers built against FSharp.Analyzers.SDK 0.42. Checkout the FSharp.Analyzers.SDK release notes of [0.41.1](https://github.com/ionide/FSharp.Analyzers.SDK/releases/tag/v0.41.1) and [0.42.0](https://github.com/ionide/FSharp.Analyzers.SDK/releases/tag/v0.42.0) for details.

## [0.86.1] - 2026-10-29

### Changed

- [Fewer progress notifications](https://github.com/ionide/FsAutoComplete/pull/1545) - Typechecks share one "Typechecking" progress report, instead of one report per file. Its message lists the files being checked and, after a save, how many of the dependent files are done, with a percentage. Cancelling the report stops the checks of the dependent files that did not run yet. With `backgroundServiceProgress` on, the analyzers of a file share one "Analyzing" report the same way. (thanks @TheAngryByrd!)

## [0.86.0] - 2026-10-23

### Changed

- *Breaking*: [FsAutoComplete runs on .NET 10](https://github.com/ionide/FsAutoComplete/pull/1550) - The server targets `net10.0` only, so it needs the .NET 10 SDK, or at least the .NET 10 runtime. The projects it loads can still target `net8.0`, `net9.0` or any other framework, and a `global.json` that pins the .NET 8 or 9 SDK keeps working. FSharp.Analyzers.SDK targets .NET 10 since 0.38, and FsAutoComplete hosts the analyzers in its own process (thanks @Thorium!)
- *Breaking*: Update FSharp.Analyzers.SDK to `0.41.0`, FSharp.Compiler.Service to `43.12.402` and FSharp.Core to `10.1.402`. FsAutoComplete only loads analyzers that were built against FSharp.Analyzers.SDK 0.41, such as Ionide.Analyzers `0.20.0` and G-Research.FSharp.Analyzers `0.26.0`. Until now it hosted 0.37 and skipped the current releases of both. Checkout the [FSharp.Analyzers.SDK release notes](https://github.com/ionide/FSharp.Analyzers.SDK/releases/tag/v0.41.0) for details.

### Added

- Installing FsAutoComplete with a .NET SDK older than 10 installs a placeholder, instead of failing with "Settings file 'DotnetToolSettings.xml' was not found in the package". The placeholder says to install the .NET 10 SDK, on the console and as the error of the `initialize` request, which editors show.

## [0.85.4] - 2026-10-15

### Fixed

- [Internal: `gotoTest` no longer fails in a Release build](https://github.com/ionide/FsAutoComplete/pull/1562) - The test project always builds the `GoToCSharp` fixture in Debug.

## [0.85.3] - 2026-10-12

### Fixed

- [textDocument/definition fails to decompile .NET assemblies](https://github.com/ionide/FsAutoComplete/pull/1561) -  Update `ICSharpCode.Decompiler` package to `11.1.0` version. This fixes decompilation error when doing "go to definition" action. Previous version of this package was of year 2023.

## [0.85.2] - 2026-10-10

### Fixed

- [Loading projects no longer leaves MSBuild threads behind](https://github.com/ionide/FsAutoComplete/pull/1558) - Update `Ionide.ProjInfo` to `0.75.3`. With MSBuild 18, every design-time build left an in-process node thread behind that kept the evaluated projects in memory. Checkout the [Ionide.ProjInfo release notes](https://github.com/ionide/proj-info/releases/tag/v0.75.3) for more details.

## [0.85.1] - 2026-10-10

### Changed

- [Find References skips files that do not contain the name](https://github.com/ionide/FsAutoComplete/pull/1557) - With the transparent compiler, a file is only searched when its text contains the name of the symbol as a whole identifier. Before, FCS imported the references of every project it searched, also of projects with no file that uses the name. On the Fantomas solution, Find References takes 1.5 s instead of about 3 s and adds about 215 MB to memory instead of about 480 MB.

### Fixed

- [The first hover in a file is fast again](https://github.com/ionide/FsAutoComplete/pull/1557) - Since 0.85.0, the first hover in a file listed every entity of every referenced assembly to resolve `<see cref>` links, also when the tooltip had none. It took over a second and kept 50 to 70 MB. The list is now only built for a tooltip with a cref.
- [`DisableInMemoryProjectReferences` works again](https://github.com/ionide/FsAutoComplete/pull/1557) - The setting had no effect since 0.66.0. With it on, a referenced F# project comes from its output DLL instead of its source files, with both compilers.

## [0.85.0] - 2026-10-09

### Added

- [Emit declaration and definition semantic token modifiers](https://github.com/ionide/FsAutoComplete/pull/1551) - Function, method and type definitions get the `definition` modifier, abstract members and signature file declarations get the `declaration` modifier (thanks @huaixv!)
- [Resolve cref links in hover and documentation](https://github.com/ionide/FsAutoComplete/pull/1527) - `<see cref>` and `<seealso cref>` targets show clean display text, and documentation links carry their source location (thanks @NatElkins!)

### Changed

- [Analyzer code actions show the replacement, not just the code](https://github.com/ionide/FsAutoComplete/pull/1549) - An analyzer fix is titled like "Fix FR0136 -> Guid.NewGuid()", so several fixes for one span no longer look the same (thanks @Thorium!)
- [Only parse the files of test projects for test detection](https://github.com/ionide/FsAutoComplete/pull/1553) - Test detection skips projects that do not reference Expecto, NUnit or xUnit, and parses files with the parsing options of their project. With the transparent compiler this keeps much less of the workspace in memory.
- [Cache source lines, stream file bytes, and trim hot-path allocations](https://github.com/ionide/FsAutoComplete/pull/1535) (thanks @Thorium!)
- [Make DiscoverTests() exit early if there are no projects present at all](https://github.com/ionide/FsAutoComplete/pull/1539) (thanks @Numpsy!)
- Update `Fantomas.Client` to `0.12.0-beta-004` and `Ionide.ProjInfo` to `0.75.1`. Checkout the [Fantomas.Client changelog](https://github.com/fsprojects/fantomas/blob/main/src/Fantomas.Client/CHANGELOG.md) and the [Ionide.ProjInfo release notes](https://github.com/ionide/proj-info/releases/tag/v0.75.1) for more details.
- Releases are published when a new version is added to `CHANGELOG.md` on `main`, instead of from a tag. The GitHub release links to the published package on NuGet.

### Fixed

- [A project load that throws no longer ends the language server](https://github.com/ionide/FsAutoComplete/pull/1554) - The exception is logged and requests return errors, instead of the process ending.
- [`vstest.console` stops after each test discovery and run](https://github.com/ionide/FsAutoComplete/pull/1554) - Before, each one left a process running until FSAC exited.

## [0.84.0] - 2026-08-29

### Added

- [Go to definition navigates between signature and implementation files](https://github.com/ionide/FsAutoComplete/pull/1544) - Go to definition resolves to the declaration in the signature file when a symbol has one, and to the matching definition in the implementation file when the cursor is already on that signature declaration
- Fantomas now reports which Fantomas a folder resolved to and where it was found, and whether its daemon could be started, to the `Fantomas` log. Previously nothing told a tool resolved from the `PATH` apart from the version a repository pins.
- Settings in the resolved Fantomas configuration that Fantomas could not act on - a `fsharp_` setting it does not have, or one carrying a value it cannot parse - are logged and shown once per file, naming the Fantomas version that could not act on them and offering to open the `.editorconfig` files involved and the file being formatted. Formatting still succeeds using defaults, so until now such a setting quietly did not apply. Only Fantomas 8 daemons report these.

### Changed

- ENHANCEMENT [Update analyzer package versions](https://github.com/ionide/FsAutoComplete/pull/1542) - Update the analyzer and project-system packages for FSharp.Core 10.1 and FCS 43.12 compatibility.
- Update `Fantomas.Client` to `0.12.0-beta-002`. Checkout the [changelog](https://github.com/fsprojects/fantomas/blob/main/src/Fantomas.Client/CHANGELOG.md) for more details.

### Fixed

- The Fantomas daemons FSAC starts are now shut down with the language server. The service owning them was never disposed, so every `fantomas daemon` process FSAC launched outlived the session that launched it.
- Fantomas failures other than a formatting error now report the message Fantomas wrote instead of a dump of the response record. `DaemonCreationFailed` in particular carries the standard error of the daemon that would not start, which was previously discarded.
- A cancelled format request is no longer reported to the user as a formatting failure.
- [Disable inline values by default to restore pipeline hints](https://github.com/ionide/FsAutoComplete/pull/1456) - `InlineValueProvider` is no longer advertised by default, restoring pipeline hints during normal editing (closes [#1214](https://github.com/ionide/FsAutoComplete/issues/1214))

## [0.83.0] - 2026-02-04

### Added

- [CallHierarchyOutgoingCalls support](https://github.com/ionide/FsAutoComplete/pull/1418) (thanks @TheAngryByrd!)
- [Add ShowExternalDocumentation config to disable tooltip documentation link](https://github.com/ionide/FsAutoComplete/pull/1443)

### Changed

- [Update FSharp analyzers 0.35.0 and Ionide.Analyzers 0.14.11](https://github.com/ionide/FsAutoComplete/pull/1445) (thanks @TheAngryByrd!)

### Fixed

- [Prevent console output interference with LSP communication](https://github.com/ionide/FsAutoComplete/pull/1446) (thanks @TheAngryByrd!)
- [Fix missing project load notifications](https://github.com/ionide/FsAutoComplete/pull/1439) (thanks @TheAngryByrd!)

## [0.82.0] - 2025-12-07

### Changed

- [Make semantic token mapping more accurate](https://github.com/ionide/FsAutoComplete/pull/1434) (thanks @ijklam!)
- Update Ionide.ProjInfo and related packages to version `0.74.1` Checkout the [release notes](https://github.com/ionide/proj-info/releases/tag/v0.74.1) for more details. (thanks @TheAngryByrd!) 

## [0.81.0] - 2025-11-12

### Added

- [F# 10 and .NET 10 support](https://github.com/ionide/FsAutoComplete/pull/1429) (Thanks @TheAngryByrd)

## [0.80.1] - 2025-10-23

### Fixed

- [Fix Analyzer not loading from settings path](https://github.com/ionide/FsAutoComplete/pull/1423) (thanks @TheAngryByrd!)

## [0.80.0] - 2025-10-19

### Added
- [Allow fsharp analyzers to be loaded from nuget](https://github.com/ionide/FsAutoComplete/pull/1419) (thanks @TheAngryByrd!)
-  Update FSharp.Analyzers.SDK to `0.33.0`. Checkout the [release notes](https://github.com/ionide/FSharp.Analyzers.SDK/releases/tag/v0.33.0) for details. 
    - Notably this adds the ability to ignore analyzers via comments. [See documentation](https://ionide.io/FSharp.Analyzers.SDK/content/getting-started/Ignore%20Analyzer%20Hits.html)]

## [0.79.2] - 2025-09-27

### Added
- [Test Explorer Support via VSTest](https://github.com/ionide/FsAutoComplete/pull/1383) (thanks @farlee2121!)
- [add warnon to the list of hash directives](https://github.com/ionide/FsAutoComplete/pull/1416) (thanks @Martin521!)
- [Add Logging to FSharp.Analyzer.SDK](https://github.com/ionide/FsAutoComplete/pull/1413) (thanks @TheAngryByrd!)

## [0.78.5] - 2025-08-02

### Changed

- [Update FSharp.Analyzers.SDK and Ionide.Analyzers to version 0.32.1 and 0.14.7](https://github.com/ionide/FsAutoComplete/pull/1382/files)
- Checkout [FSharp.Analyzers.SDK release notes](https://github.com/ionide/FSharp.Analyzers.SDK/releases/tag/v0.32.1) for more details
- Checkout [Ionide.Analyzers release notes](https://github.com/ionide/ionide-analyzers/releases/tag/v0.14.7) for more details

## [0.78.4] - 2025-07-12

### Changed

- [Update FSharp.Analyzers.SDK to 0.32.0 and Ionide.Analyzers to 0.14.6, Fixing ReturnStructPartialActivePatternAnalyzer](https://github.com/ionide/ionide-analyzers/pull/152) (thanks @TheAngryByrd)
- Checkout [FSharp.Analyzers.SDK release notes](https://github.com/ionide/FSharp.Analyzers.SDK/releases/tag/v0.32.0) for more details
- Checkout [Ionide.Analyzers release notes](https://github.com/ionide/ionide-analyzers/releases/tag/v0.14.6) for more details

## [0.78.3] - 2025-06-01

### Changed

- [Update Ionide.ProjInfo and related packages to version 0.71.2](https://github.com/ionide/FsAutoComplete/pull/1378) check out Ionide.ProjInfo [release notes](https://github.com/ionide/proj-info/releases/tag/v0.71.2) for more details.
- [Remove unused Debug settings](https://github.com/ionide/FsAutoComplete/pull/1376) (thanks @svenvanheugten)


## [0.78.1] - 2025-05-17

### Changed

- [Update Ionide.ProjInfo and related packages to version 0.71.1](https://github.com/ionide/proj-info/releases/tag/v0.71.1) check out Ionide.ProjInfo [release notes](https://github.com/ionide/proj-info/releases/tag/v0.71.1) for more details.

## [0.78.0] - 2025-05-17

### Changed 

- [Update FSharp.Compiler.Service 43.9.300, FSharp.Analyzers.SDK 0.31.0](https://github.com/ionide/FsAutoComplete/pull/1374) (thanks @TheAngryByrd)

## [0.77.7] - 2025-05-05

### Fixed

- [Enable completion of indented hash directives](https://github.com/ionide/FsAutoComplete/pull/1371) (thanks @Martin521)
- [Add guards for MsBuild file watching in ProjectWorkspace](https://github.com/ionide/FsAutoComplete/pull/1370) (thanks @TheAngryByrd)


## [0.77.5] - 2025-03-25

### Changed

- [Update FSharp.Analyzers.SDK to 0.30.0](https://github.com/ionide/FsAutoComplete/pull/1369) (thanks @TheAngryByrd)
- [Update to Ionide.LSP 0.7.0](https://github.com/ionide/FsAutoComplete/pull/1368) (thanks @TheAngryByrd)

## [0.77.4] - 2025-03-06

### Changed

- [Update FSharp.Analyzers.SDK to 0.29.1](https://github.com/ionide/FsAutoComplete/pull/1367) - Fixes issue where FSAC would lock analyzer dlls on Windows OSes

### Fixed

- [Fix textDocument/hover for function, generic and tuple alias types](https://github.com/ionide/FsAutoComplete/pull/1365) and [#1366](https://github.com/ionide/FsAutoComplete/pull/1366) (Thanks @SoxPopuli!)


## [0.77.3] - 2025-03-02

### Changed

- [Add exclusion config for parens analyzer](https://github.com/ionide/FsAutoComplete/pull/1363) (thanks @brianrourkeboll)

## [0.77.2] - 2025-02-17

### Changed

- [Update ProjInfo to 0.70.2](https://github.com/ionide/FsAutoComplete/pull/1358) (thanks @TheAngryByrd) - Fixes slow builds when using binlogs with Graph based builds

## [0.77.1] - 2025-02-14

### Fixed

- [Update ProjInfo to 0.70.1](https://github.com/ionide/FsAutoComplete/pull/1357) (thanks @TheAngryByrd) - This fixes an issue with trying to design time build projects that can't be built

## [0.77.0] - 2025-02-12

### Changed

- [Update to FSharp.Compiler.Service 43.9.201](https://github.com/ionide/FsAutoComplete/pull/1355) (thanks @TheAngryByrd) See [FCS Release Notes](https://github.com/dotnet/fsharp/blob/main/docs/release-notes/.FSharp.Compiler.Service/9.0.200.md)
- [Transparent Compiler usage changes](https://github.com/ionide/FsAutoComplete/pull/1356) (thanks @TheAngryByrd)

## [0.76.2] - 2025-02-09

### Added 

- [Added ability to search workspace by symbol name](https://github.com/ionide/FsAutoComplete/pull/1348) (thanks @1eyewonder!)

### Fixed

- [Preserve Whitespace in fsproj file.](https://github.com/ionide/FsAutoComplete/pull/1328) (thanks goswinr!)
- [Tooltip: Add constraints to return types inner generics](https://github.com/ionide/FsAutoComplete/pull/1342) (thanks @TheAngryByrd!)
- [CodeFix: AddPrivateAccessModifier code fix handle getter setter access separately](https://github.com/ionide/FsAutoComplete/pull/1346) (thanks @dawedawe!)
- [Tooltip: add missing space in signature creation](https://github.com/ionide/FsAutoComplete/pull/1347) (thanks @dawedawe!)
- [Tooltip: fix func signature for empty param names](https://github.com/ionide/FsAutoComplete/pull/1351) (thanks @dawedawe!)
- [Docs: Update creating CodeFix documentation](https://github.com/ionide/FsAutoComplete/pull/1331) (thanks edgarfgp!)
- [Internal: Added build debug to prelaunch task in tests](https://github.com/ionide/FsAutoComplete/pull/1332) (thanks 1eyewonder!)
- [Internal: Bring back fantomas](https://github.com/ionide/FsAutoComplete/pull/1343) (thanks dawedawe!)

### Changed

- [CodeFix: Wrap arg in parens when needed when adding new keyword](https://github.com/ionide/FsAutoComplete/pull/1335) (thanks @brianrourkeboll!)
- [Analyzer: Enable unnecessary parentheses analyzer by default](https://github.com/ionide/FsAutoComplete/pull/1336) (thanks @brianrourkeboll!)
- [Docs: Add link Zed extension in README](https://github.com/ionide/FsAutoComplete/pull/1345) (thanks @drhumlen!)
- [Internal: Update to Fantomas 7.0.0](https://github.com/ionide/FsAutoComplete/pull/1344) (thanks @dawedawe!)
- [Internal: Remove References to Net6 & Net7](https://github.com/ionide/FsAutoComplete/pull/1349) (thanks 1eyewonder!)

## [0.75.0] - 2024-11-24

### Added

- [Support F# 9 language features and toolin  g](https://github.com/ionide/FsAutoComplete/pull/1324)
- Support for .NET 9 SDKS

### Removed

- Support for .NET 6 and .NET 7 SDKs

## [0.74.1] - 2024-09-07

### Added

- [Allow generating match cases for DU cases when the match is empty](https://github.com/ionide/FsAutoComplete/pull/1309) (thanks @gbtb!)

### Fixed

- [Fix the floating code lens issues reported by many users](https://github.com/ionide/FsAutoComplete/pull/1319) (thanks @TheAngryByrd!)

### Changed

- [Update Fantomas.Client to get fixes for global fantomas installs](https://github.com/ionide/FsAutoComplete/pull/1320) (thanks @nojaf!)

## [0.74.0] - 2024-08-18

### Changed

- [Updated to F# compiler libraries from the .NET 8.0.400 SDK](https://github.com/ionide/FsAutoComplete/pull/1317)
- [Render a better return type for constructors](https://github.com/ionide/FsAutoComplete/pull/1312) (thanks @dawedawe!)
- [Refactorings for better perf on hot paths](https://github.com/ionide/FsAutoComplete/pull/1308) (Thanks @1eyewonder)

## [0.73.2] - 2024-06-17

### Changed

- Tweaked the logic for the two new settings to prevent overly-notifying users.
- Use the new generated LSP models (thanks @TheAngryByrd!)
- [Fix the insert of opened namespaces for completions](https://github.com/ionide/FsAutoComplete/pull/1300) (thanks @MrLuje!)

## [0.73.1] - 2024-05-23

### Added

- [New, explicit FSI settings for editor analysis and FSI invocation](https://github.com/ionide/FsAutoComplete/pull/1299)
  * Before, `FSharp.FSIExtraParameters` was used for both script analysis in the LSP as well as launching FSI instances in editors. Some FSI options are only intended to be used for direct FSI invocation (see [docs](https://learn.microsoft.com/en-us/dotnet/fsharp/language-reference/fsharp-interactive-options) for more details) and so break editor analysis. We've introduced two settings to separate these concerns. If the old setting is provided along either of the new options, the old setting will be used but a warning message will be shown in the editor.
    * `FSharp.FSIExtraInteractiveParameters` is now used for launching FSI instances in editors
    * `FSharp.FSIExtraSharedParameters` is used for editor analysis
  * An editor should concatenate these together when launching an FSI instance. In a future release, we will be deprecating/removing the `FSharp.FSIExtraParameters` setting.

### Changed

- [Tooltips now render generic type parameters with multiple parts correctly](https://github.com/ionide/FsAutoComplete/pull/1298) (thanks @dawedawe!)
- [Tooltips now render optional args as `?name: type` instead of `name: option<type>`](https://github.com/ionide/fsautocomplete/pull/1297) (thanks @dawedawe!)

## [0.73.0] - 2024-05-15

### Added

- [OpenTelemetry Metrics for FSAC itself](https://github.com/ionide/FsAutoComplete/pull/1281)
- [Support the new Transparent Compiler available in the FSharp Compiler Services](https://github.com/ionide/FsAutoComplete/pull/1240) (thanks @TheAngryByrd!)
  * This new analysis mode can be enabled by using the `--use-fcs-transparent-compiler` command line option when launching FSAC. It is snapshot-based and should be faster than the previous APIs, but may be unstable and may [use more memory](https://github.com/dotnet/fsharp/issues/16979). As a result, it is still in an experimental mode and must be opted-in to.
- New Codefixes:
  * [Converts a classic lambda expression to F# 8's new Dot-Lambda syntax](https://github.com/ionide/fsautocomplete/pull/1251) (thanks @nojaf!)
  * [Converts F# 8's new Dot-Lambda syntax to a classic lambda expression](https://github.com/ionide/fsautocomplete/pull/1264) (thanks @Tangent-90!)
  * [Ignore an expression](https://github.com/ionide/FsAutoComplete/pull/1253) (thanks @nojaf!)
  * [Add a binding in a source file to the matching signature file](https://github.com/ionide/FsAutoComplete/pull/1249) (thanks @nojaf!)
  * [Update a type definition in a source file to the matching definition in a signature file](https://github.com/ionide/FsAutoComplete/pull/1244) (thanks @nojaf!)
  * [Add a type alias in a source file to the matching signature file](https://github.com/ionide/FsAutoComplete/pull/1243) (thanks @nojaf!)

### Changed

- [The "Separate digits by groups" code action now can group numbers into groups of 4, not just 3](https://github.com/ionide/fsautocomplete/pull/1262) (thanks @Tangent-90!)
- [Fixes for the "Remove Unnecessary Parentheses" code fix](https://github.com/ionide/FsAutoComplete/pull/1286) (thanks @brianrourkeboll!)
- [Fixes for when the "Generate Xml Documentation" code action is available](https://github.com/ionide/FsAutoComplete/pull/1292) (thanks @dawedawe!)

## [0.72.3] - 2024-05-05

### Added

- [FSAC publishes a net8.0 TFM version of the tool as well, to prevent issues when running across TargetFrameworks](https://github.com/ionide/FsAutoComplete/pull/1281)
- [Long-running actions like typechecking specific files can now be cancelled by users](https://github.com/ionide/FsAutoComplete/pull/1274) (thanks @TheAngryByrd)

### Fixed

- [Fix restoring multiple script file NuGet dependencies in parallel](https://github.com/ionide/FsAutoComplete/pull/1275) (thanks @TheAngryByrd)

## [0.72.2] - 2024-04-30

### Fixed

- [Use actualRootPath instead of p.RootPath when peeking workspaces](https://github.com/ionide/FsAutoComplete/pull/1278) (thanks @oupson)

## [0.72.1] - 2024-04-25

### Added 

- [Show additional diagnostics specific to script files](https://github.com/ionide/FsAutoComplete/pull/1248) (thanks @TheAngryByrd)
- [Add some code fixes for type mismatch](https://github.com/ionide/FsAutoComplete/pull/1250) (thanks @nojaf)

### Fixed

- [Shift multiline paren contents less aggressively](https://github.com/ionide/FsAutoComplete/pull/1242) (thanks @brianrourkeboll)
- [fix unicode characters in F# compiler diagnostic messages](https://github.com/ionide/FsAutoComplete/pull/1265) (thanks @MrLuje)
- [Place XML doc lines before any attribute lists](https://github.com/ionide/FsAutoComplete/pull/1267) (thanks @dawedawe)
- [Don't generate params for explicit getters/setters](https://github.com/ionide/FsAutoComplete/pull/1268) (thanks @dawedawe)
- [Fix Nuget Script Restores when doing them in parallel](https://github.com/ionide/FsAutoComplete/pull/1275) (thanks @TheAngryByrd)

### Changed

- [Migrate Codefix Scaffolding](https://github.com/ionide/FsAutoComplete/pull/1256) (thanks @nojaf)
- [Bump ProjInfo to 0.64.0](https://github.com/ionide/FsAutoComplete/pull/1270) Check out the [release notes](https://github.com/ionide/proj-info/releases/tag/v0.64.0) for more details (thanks @baronfel) 
  * Fixes Loading Projects in some cases
  * Adds Traversal Project support

## [0.71.0] - 2024-03-07

### Added

- [Add unnecessary parentheses analyzer & code fix](https://github.com/fsharp/FsAutoComplete/pull/1235) (thanks @brianrourkeboll)

### Fixed

- [Fix debugger regression](https://github.com/fsharp/FsAutoComplete/pull/1230/files) (thanks @baronfel)

### Changed

- [Slightly better Project Loading messages](https://github.com/fsharp/FsAutoComplete/pull/1234) (thanks @TheAngryByrd)
- [add missing keyword list and extra information](https://github.com/fsharp/FsAutoComplete/pull/1226) (thanks @jkone27)
- [Speed up project load times](https://github.com/fsharp/FsAutoComplete/pull/1245) (thanks @TheAngryByrd)

## [0.70.1] - 2024-02-13

### Fixed

- [Fix the OutputPath returned from Project data so that it uses the executable/loadable assembly instead of reference assemblies.](https://github.com/fsharp/FsAutoComplete/pull/1230/)

### Changed

- [Analyzers: Update analyzers support to 0.24.0](https://github.com/fsharp/FsAutoComplete/pull/1229) (thanks @nojaf)


## [0.70.0] - 2024-02-06

### Changed

- [Update Ionide.ProjInfo and enable support for Reference Assemblies where they exist](https://github.com/fsharp/FsAutoComplete/pull/1228)

## [0.69.0] - 2024-01-14

### Added

- [Codefix: Update value in signature file](https://github.com/fsharp/FsAutoComplete/pull/1161) and [1220](https://github.com/fsharp/FsAutoComplete/pull/1220) (thanks @nojaf)

### Changed

- [Analyzers: Update analyzers support to 0.23.0](https://github.com/fsharp/FsAutoComplete/pull/1217) (thanks @dawedawe)

### Fixed

- [fix and improves l10n](https://github.com/fsharp/FsAutoComplete/pull/1181) (thanks @Tangent-90)
- [Fix AP signatures for APs with names which are substrings of other APs](https://github.com/fsharp/FsAutoComplete/pull/1211) (thanks @dawedawe)
- [fixing caching of cancelled cached tasks](https://github.com/fsharp/FsAutoComplete/pull/1221) (thanks @TheAngryByrd)

## [0.68.0] - 2023-11-17

### Added

- [Dotnet 8 support](https://github.com/fsharp/FsAutoComplete/pull/1175) (Thanks @baronfel & @TheAngryByrd)
- [F# 8 Support](https://github.com/fsharp/FsAutoComplete/pull/1180) (Thanks @baronfel & @nojaf & @dawedawe)

### Changed

- [Updates Ionide.LanguageServerProtocol to 0.4.20](https://github.com/fsharp/FsAutoComplete/pull/1190) (Thanks @TheAngryByrd)
- [Update IcedTasks 0.9.2](https://github.com/fsharp/FsAutoComplete/pull/1197) (Thanks @TheAngryByrd)
- [Paket Simplify](https://github.com/fsharp/FsAutoComplete/pull/1204) (Thanks @1eyewonder)

### Fixed

- [Do ordinal string comparisons](https://github.com/fsharp/FsAutoComplete/pull/1193) (Thanks @dawedawe)
- [fix typo in FullNameExternalAutocomplete default value](https://github.com/fsharp/FsAutoComplete/pull/1196) (Thanks @MrLuje)
- [Fix tooltip errorhandling]()(https://github.com/fsharp/FsAutoComplete/pull/1195) (Thanks @pblasucci & @TheAngryByrd)

## [0.67.0] - 2023-10-28

### Changed

- [Better Completion for ExternalAutocomplete functions](https://github.com/fsharp/FsAutoComplete/pull/1178) (Thanks @Tangent-90!)
- LSP Refactoring [1179](https://github.com/fsharp/FsAutoComplete/pull/1179) [1188](https://github.com/fsharp/FsAutoComplete/pull/1188) (Thanks @TheAngryByrd)
- [Fix Spelling](https://github.com/fsharp/FsAutoComplete/pull/1182) (Thanks @TheAngryByrd)

### Fixed
- [Json serializer error can cause server crash ](https://github.com/fsharp/FsAutoComplete/pull/1189) (Thanks @TheAngryByrd)
- [Fixes a race condition with ProgressListener.End](https://github.com/fsharp/FsAutoComplete/pull/1183) (Thanks @TheAngryByrd)

## [0.66.1] - 2023-10-15

### Changed

- Fixed a bug in inlay hints generation for constructors and methods that would cause a crash on members with optional or ParamArray parameters.

## [0.66.0] - 2023-10-15

### Removed

- [The following options have been removed from the LSP. The old CLI options will trigger a warning if present, but will not crash the server]((https://github.com/fsharp/FsAutoComplete/pull/1174)) (Thanks @TheAngryByrd!)
  * The older, Non-Adaptive LSP implementation (in favor of using the Adaptive LSP server)
  * NamedText (in favor of RoslynSourceText)

### Changed

- [The Inlay Hints' Parameter Hints learned how to show parameter hints for constructor arguments and method parameters](https://github.com/fsharp/FsAutoComplete/pull/1176)

## [0.65.0] - 2023-10-09

### Added
- [Incoming Call Hierarchy](https://github.com/fsharp/FsAutoComplete/pull/1164) (thanks @TheAngryByrd!)

### Fixed 
- [Ignore requests that would cause circular dependencies in project references](https://github.com/fsharp/FsAutoComplete/pull/1173) (thanks @dawedawe!)

## [0.64.1] - 2023-10-05

### Fixed
- [fix the Define active pattern](https://github.com/fsharp/FsAutoComplete/pull/1170) (thanks @dawedawe!)

## [0.64.0] - 2023-09-27

### Added 
- [Add CodeActions for Number Constants: Convert between bases, Add digit group separators](https://github.com/fsharp/FsAutoComplete/pull/1167) (thanks @BooksBaum!)

### Changed
- [Default to RoslynSourceText](https://github.com/fsharp/FsAutoComplete/pull/1168) (thank @TheAngryByrd!)

## [0.63.1] - 2023-09-18

### Fixed
- [fix an expecto test detection](https://github.com/fsharp/FsAutoComplete/pull/1165) (Thanks @TheAngryByrd!)

## [0.63.0] - 2023-09-06

### Added
- [Add support for Expecto theory tests](https://github.com/fsharp/FsAutoComplete/pull/1160) (thanks @Numpsy!)
- [Add Scaffolding for Generating Codefixes](https://github.com/fsharp/FsAutoComplete/pull/1158) (thanks @nojaf!)
### Changed
- [Extract out AST-collecting-walker to a separate function + abstract class](https://github.com/fsharp/FsAutoComplete/pull/1154) (thanks @baronfel!)

### Fixed
- [Fixed File Index out of range issues](https://github.com/fsharp/FsAutoComplete/pull/1152) (thanks @Happypig375!)

## [0.62.0] - 2023-08-21

### Added

- A new flag for controlling FSAC's support of ParallelReferenceResolution - `fsharp.fsac.parallelReferenceResolution`. If true, this allows for more parallelization of the compilation.

### Changed

- Updated Ionide.LanguageServerProtocol to get better LSP 3.17 support
- Updated to FCS 7.0.400!

### Fixed

- [Massively improved the performance of comparing file paths in the LSP server](https://github.com/fsharp/FsAutoComplete/pull/1139) (thanks @TheAngryByrd!)
- [Improved getting declarations in the Adaptive LSP Server](https://github.com/fsharp/FsAutoComplete/pull/1150) (thanks @TheAngryByrd!)


## [0.61.1] - 2023-07-22

### Fixed

- [Reduce project option duplication, reducing memory usage](https://github.com/fsharp/FsAutoComplete/pull/1147) (thanks @TheAngryByrd!)


## [0.61.0] - 2023-07-16

### Added 

- [Codefix: Add codefix for redundant attribute suffix.](https://github.com/fsharp/FsAutoComplete/pull/1132) (thanks @nojaf!)
- [Add module to SemanticTokenTypes](https://github.com/fsharp/FsAutoComplete/pull/1137) (thanks @nojaf!)
- [Codefix: Add type annotations to entire function](https://github.com/fsharp/FsAutoComplete/pull/1138) (thanks @nojaf!)
- [Codefix: RemovePatternArgument quick fix](https://github.com/fsharp/FsAutoComplete/pull/1142) (thanks @edgarfgp!)
- [Codefix:  for interpolated string](https://github.com/fsharp/FsAutoComplete/pull/1143), [fix #1](https://github.com/fsharp/FsAutoComplete/pull/1146) (thanks @nojaf!)

### Changed

- [Swap maybe for option CEs](https://github.com/fsharp/FsAutoComplete/pull/1131) (thanks @TheAngryByrd!)

### Fixed

- [Make ServerProgressReport threadsafe](https://github.com/fsharp/FsAutoComplete/pull/1130) (thanks @TheAngryByrd!)
- [Fix range handling for code completion in interpolated strings](https://github.com/fsharp/FsAutoComplete/pull/1133) (thanks @kojo12228!)
- [Fixing Typos](https://github.com/fsharp/FsAutoComplete/pull/1136) (thanks @TheAngryByrd!)
- [FSAC Not exiting on macos/linux](https://github.com/fsharp/FsAutoComplete/pull/1141) (thanks @TheAngryByrd!)
- [CI not failing on focused tests](https://github.com/fsharp/FsAutoComplete/pull/1145) (thanks @TheAngryByrd!)

### Removed

- [Remove old eventlistener](https://github.com/fsharp/FsAutoComplete/pull/1134) (thanks @TheAngryByrd!)

## [0.60.1] - 2023-07-01

### Added

- [A new set of settings for excluding files from built-in analyzers](https://github.com/fsharp/FsAutoComplete/pull/1120) (thanks @TheAngryByrd!)
- [A new setting for choosing the ISourceText implementation, along with a Roslyn-based implementation](https://github.com/fsharp/FsAutoComplete/pull/1123) (thanks @TheAngryByrd!)
- [The Generate Xml Doc codefix now works on properties with getters and setters](https://github.com/fsharp/FsAutoComplete/pull/1126) (thanks @dawedawe!)

## [0.60.0] - 2023-06-14

### Added

- [A new codefix for generating missing parameters and return types for XML Documentation](https://github.com/fsharp/FsAutoComplete/pull/1108) (thanks @dawedawe!)

### Fixed

- [Abstract classes generation now handles members with attributes](https://github.com/fsharp/FsAutoComplete/pull/1107)

### Changed

- [The FSharp.Compiler.Services were updated to 43.7.300, matching the F# Compiler shipped in .NET 7.0.300](https://github.com/fsharp/FsAutoComplete/pull/1116) (thanks @TheAngryByrd!)

## [0.59.6] - 2023-04-21

### Added

- [A new codefix to add the 'private' access modifier to bindings and types](https://github.com/fsharp/fsautocomplete/pull/1089) (thanks @dawedawe!)

### Fixed

- [Make the 'convert to positional DU pattern' codefix work in more cases](https://github.com/fsharp/fsautocomplete/pull/1090) (thanks @dawedawe!)
- [Handle text changes when they are empty in the classic LSP Server](https://github.com/fsharp/fsautocomplete/pull/1100) (thanks @augustfengd!)
- [Detect Expecto's Task-based tests](https://github.com/fsharp/fsautocomplete/pull/1105) (thanks @ratsclub!)

### Changed

- [Update Ionide.ProjInfo to get more logging](https://github.com/fsharp/fsautocomplete/pull/1093) (thanks @theangrybyrd!)
- [Update tooltips and Info Panel documentation](https://github.com/fsharp/fsautocomplete/pull/1099) (thanks @MaximeMangel!)
- [Update the xml doc generation codefix to work in more places](https://github.com/fsharp/fsautocomplete/pull/1106) (thanks @dawedawe!)
- [Make async more pervasive in the codebase and use AsyncAdaptive values in the Adaptive LSP](https://github.com/fsharp/FsAutoComplete/pull/1088) (thanks @theangrybyrd!)


## [0.59.5] - 2023-04-21

### Added

- [A new codefix to add the 'private' access modifier to bindings and types](https://github.com/fsharp/fsautocomplete/pull/1089) (thanks @dawedawe!)

### Fixed

- [Make the 'convert to positional DU pattern' codefix work in more cases](https://github.com/fsharp/fsautocomplete/pull/1090) (thanks @dawedawe!)
- [Handle text changes when they are empty in the classic LSP Server](https://github.com/fsharp/fsautocomplete/pull/1100) (thanks @augustfengd!)
- [Detect Expecto's Task-based tests](https://github.com/fsharp/fsautocomplete/pull/1105) (thanks @ratsclub!)

### Changed

- [Update Ionide.ProjInfo to get more logging](https://github.com/fsharp/fsautocomplete/pull/1093) (thanks @theangrybyrd!)
- [Update tooltips and Info Panel documentation](https://github.com/fsharp/fsautocomplete/pull/1099) (thanks @MaximeMangel!)
- [Update the xml doc generation codefix to work in more places](https://github.com/fsharp/fsautocomplete/pull/1106) (thanks @dawedawe!)
- [Make async more pervasive in the codebase and use AsyncAdaptive values in the Adaptive LSP](https://github.com/fsharp/FsAutoComplete/pull/1088) (thanks @theangrybyrd!)

## [0.59.4] - 2023-03-19

### Fixed

- [The Adaptive Server no longer sends errors for `textDocument/documentHighlight` calls that there is no symbol information for](https://github.com/fsharp/FsAutoComplete/pull/1075) (Thanks @haodeon!)

## [0.59.3] - 2023-03-19

### Added

- [A new command called `fsproj/renameFile` for renaming a file in the context of a particular project](https://github.com/fsharp/FsAutoComplete/pull/1075) (thanks @MangelMaxime!)

### Fixed

- [Only add a file once to a given project](https://github.com/fsharp/FsAutoComplete/pull/1076) (Thanks @MangelMaxime!)
- [Reduce memory consumption of the compiler typecheck cache](https://github.com/fsharp/FsAutoComplete/pull/1077) (thanks @theangrybyrd!)
  * To change the amount of typechecks kept by the compiler, change the `FSharp.fsac.cachedTypecheckCount` config value
- [Adaptive server now only reloads specific projects that changed, rather than the entire workspace](https://github.com/fsharp/FsAutoComplete/pull/1079) (Thanks @TheAngryByrd!)
- [Don't trigger the 'Replace prefix with _' codefix on _ matches](https://github.com/fsharp/FsAutoComplete/pull/1083) (Thanks @dawedawe!)
- [Handle `workspace/didChangeConfiguration` requests that don't provide an `FSharp` config property](https://github.com/fsharp/FsAutoComplete/pull/1084) (thanks @razzmatazz!)
- [Some threadpool exhaustion fixes due to blocking threads](https://github.com/fsharp/FsAutoComplete/pull/1080) (Thanks @TheAngyrByrd!)
- [Fix Adaptive server to lazily load projects specified instead of loading all projects in the workspace](https://github.com/fsharp/FsAutoComplete/pull/1082) (Thanks @TheAngryByrd!)

## [0.59.2] - 2023-03-12

### Added

- [A new codefix that converts 'bare' ///-comments to full XML documentation comments](https://github.com/fsharp/fsautocomplete/pull/1068) (thanks @dawedawe!)

### Changed

- [Enhancements to Find All References and Rename operations](https://github.com/fsharp/fsautocomplete/pull/1037) (thanks @BooksBaum and @theangrybyrd!)
- [Internal errors no longer report as LSP protocol errors](https://github.com/fsharp/fsautocomplete/pull/1069)
- [TestAdapterEntry items now include module information as well](https://github.com/fsharp/fsautocomplete/pull/1071) (thanks @kojo12228!)

### Fixed

- [IndexOutOfRange issue in signatureHelp](https://github.com/fsharp/fsautocomplete/pull/1067) (thanks @vain0x!)
- [ThreadPool exhaustion issue with ProgressListener](https://github.com/fsharp/fsautocomplete/pull/1070) (thanks @theangrybyrd!)
- [The 'convert positional DU usage to named patterns' codefix now works with multiple match clauses in the same pattern](https://github.com/fsharp/fsautocomplete/pull/1073) (thanks @dawedawe!)

## [0.59.1] - 2023-02-26

### Added

- [Support for logging traces to a configured OpenTelemetry collector endpoint](https://github.com/fsharp/fsautocomplete/pull/1060) (thanks @theangrybyrd!)
  * to use this, set the CLI argument `--otel-exporter-enabled`, and set the `OTEL_EXPORTER_OTLP_ENDPOINT` the the URL of a reachable collector before launching the app
  * then, send the `fsharp.notifications.trace` configuration set to `true`, and the  fsharp.notifications.traceNamespaces` configuration set to an array of string patterns for namespaces of activities to match on.

### Changed

- [Updated the built-in Fantomas client to 0.9.0](https://github.com/fsharp/fsautocomplete/pull/1043) (thanks @nojaf!)
- Brought tooltips using signatures into line with the design guidelines (thanks @dawedawe!)
  * https://github.com/fsharp/fsautocomplete/pull/1061
  * https://github.com/fsharp/fsautocomplete/pull/1063
  * https://github.com/fsharp/fsautocomplete/pull/1064
- Flow through the `InlineValuesProvider` configuration as expected, to light up LSP support for inline values.

## [0.59.0] - 2023-02-20

### Added

- [Support for F# 7](https://github.com/fsharp/fsautocomplete/pull/1043)
  * Note that as a side effect of this, some codefixes have been temporarily disabled. We'll be working on re-enabling them in the near future in conjuntions with the F# team.

### Changed

- [`fsharp/piplineHint` is now powered by the LSP InlineValues functionality](https://github.com/fsharp/fsautocomplete/pull/1042) (thanks @kaashyapan!)
- [Test fixes and enhancements for Adaptive mode](https://github.com/fsharp/fsautocomplete/pull/1053) (thanks @theangrybyrd!)

## [0.58.5] - 2023-02-04

### Added

- Add textDocument/inlineValue from LSP 3.17
- InlineValue config option to shadow PipelineHint config option
- Fix inlayHints for typed params #1046

## [0.58.4] - 2023-02-04

### Added

- Fix crash due to missing dependency on Microsoft.Extensions.Caching.Memory

## [0.58.3] - 2023-02-04

### Changed

- [Speed, typechecking, memory usage improvements for Adaptive and normal LSP servers](https://github.com/fsharp/FsAutoComplete/pull/1036)
- [Don't compute all references unnecessarily](https://github.com/fsharp/FsAutoComplete/pull/1052)

### Removed

- The `FSharp.enableReferenceCodeLens` is deprecated, it's been replaced by the `FSharp.codeLenses.references.enabled` setting.

## [0.58.2] - 2022-11-07

### Fixed

- [Fix reference resolution when there are refassemblies involved](https://github.com/fsharp/FsAutoComplete/pull/1038) (thanks @theangrybyrd!)

## [0.58.1] - 2022-10-19

### Fixed

- [Fix tooltips for some member accesses](https://github.com/fsharp/fsautocomplete/pull/1023) (thanks @theangrybyrd!)
- [Performance enhancements for AdaptiveLSPServer and file time fixes for both servers](https://github.com/fsharp/fsautocomplete/pull/1024) (thanks @theangrybyrd!)
- [Safer directory traversal when probing for projects](https://github.com/fsharp/fsautocomplete/pull/1023) (thanks @sheridanchris!)
- [Clear diagnostics and stale project options for removed files](https://github.com/fsharp/fsautocomplete/pull/1005) (thanks @MangelMaxime!)

### Removed

- [Remove the now-obsolete --background-service-enabled option](https://github.com/fsharp/fsautocomplete/pull/952)

## [0.58.0] - 2022-10-09

### Added

- [Experimental implementation of the LSP server based on FSharp.Data.Adaptive](https://github.com/fsharp/FsAutoComplete/pull/1007). It can be enabled by passing `--adaptive-lsp-server-enabled` on the CLI. (Thanks @TheAngryByrd!)

## [0.57.4] - 2022-09-30

### Fixed

- [Update LSP library so Code Actions calls don't crash anymore](https://github.com/fsharp/FsAutoComplete/pull/1018)

## [0.57.3] - 2022-09-27

### Fixed

- [Don't let codeFixes bring down the application](https://github.com/fsharp/FsAutoComplete/pull/1016)

### Changed

- [Renamed fantomas-tool settings to fantomas](https://github.com/fsharp/FsAutoComplete/pull/1012) (Thanks @nojaf!)

## [0.57.2] - 2022-09-24

### Fixed

- [Fix request cancellation causing crashes for emacs clients](https://github.com/fsharp/FsAutoComplete/pull/1013)

## [0.57.1] - 2022-09-22

### Changed

- [Remove diagnostics for files that aren't in the workspace when they are closed](https://github.com/fsharp/FsAutoComplete/pull/1010) (thanks @Booksbaum!)
- [Improve performance/concurrency for checking files](https://github.com/fsharp/FsAutoComplete/pull/1008) (thanks @Booksbaum!)

## [0.57.0] - 2022-09-05

### Added

- [Add `fsharp/addExistingFile` LSP command](https://github.com/fsharp/FsAutoComplete/pull/1002) (Thanks @MangelMaxime!)
* Support for .NET SDK 6.0.400 and 7.0.100
  * Primary change was updating the Ionide.ProjInfo dependency

### Changed

- [Improvements/Fixes for unused declarations](https://github.com/fsharp/FsAutoComplete/pull/998) (thanks @Booksbaum!)
  * Detect more cases when values are unused
  * Fixes for associated codefix to remove or ignore the value
- [Support removing files that are outside the fsproj directory](https://github.com/fsharp/FsAutoComplete/pull/1001) (thanks @MangelMaxime!)
* Reverted back to full-text synchronization from incremental sync
  * This didn't play well with the debounced checking that we do, so we need to rethink the interaction between the features

## [0.56.2] - 2022-08-19

### Changed

- [Use incremental text sync instead of full text sync](https://github.com/fsharp/FsAutoComplete/pull/981)
- [Nicer errors when CodeLenses cannot be resolved](https://github.com/fsharp/FsAutoComplete/pull/989)
- [Removed compiler-generated and hidden types from the documentation endpoints](https://github.com/fsharp/FsAutoComplete/pull/992) (thanks @MangelMaxime!)

### Added

- [Keywords should work in tooltips consistently now](https://github.com/fsharp/FsAutoComplete/pull/982)
- [Prevent codelenses from getting out of sync with document source](https://github.com/fsharp/FsAutoComplete/pull/987)
- [Added a new command fsharp/removeFile for removing a file from a project](https://github.com/fsharp/FsAutoComplete/pull/990)

### Fixed

- [Clear stale errors when renaming a file](https://github.com/fsharp/FsAutoComplete/pull/973)
- [Respect disabling in-memory project references](https://github.com/fsharp/FsAutoComplete/pull/974)
- [Remove unused formatting from completion and signature items](https://github.com/fsharp/FsAutoComplete/pull/979)
- [Performance regresssions in typechecking files](https://github.com/fsharp/FsAutoComplete/pull/977)
- [Better precondition checking for adding new files to projects](https://github.com/fsharp/FsAutoComplete/pull/991) (thanks @MangelMaxime!)
- [support CodeLenses for single-character identifiers](https://github.com/fsharp/FsAutoComplete/pull/994)

## [0.56.0] - 2022-07-23

### Added

- [Format range provider](https://github.com/fsharp/FsAutoComplete/pull/969)
- [Info toolip for inlay hints](https://github.com/fsharp/FsAutoComplete/pull/972)
- [Rename: Add backticks to name if necessary](https://github.com/fsharp/FsAutoComplete/pull/970) (thanks @Booksbaum!)

### Fixed

- [Disable cross-project typechecking on every edit](https://github.com/fsharp/FsAutoComplete/pull/971)


## [0.55.0] - 2022-07-12

### Added

- [Support for LSP 3.17 InlayHints](https://github.com/fsharp/FsAutoComplete/pull/943)

### Fixed

- [Codelens for -1 reference no longer shown](https://github.com/fsharp/FsAutoComplete/pull/965)
- [Remove backticks for signatures in signature help](https://github.com/fsharp/FsAutoComplete/pull/964)
- [Tons of bugs and enhancements to InlayHints](https://github.com/fsharp/FsAutoComplete/pull/957) (thanks @Booksbaum!)
- [Renames and reference counts are more accurate](https://github.com/fsharp/FsAutoComplete/pull/945)
- [Fix index out of bounds in signature helpers](https://github.com/fsharp/FsAutoComplete/pull/956) (thanks @Booksbaum!)

### Changed

- [Use the parent dotnet binary to set the toolspath](https://github.com/fsharp/FsAutoComplete/pull/958)

### Removed

- [FAKE Integration](https://github.com/fsharp/FsAutoComplete/pull/961)
* Custom InlayHints - (fsharp/inlayHints, removed in favor of LSP inlayHints)

## [0.54.0] - 2022-05-29

### Fixed

- [IndexOutOfBounds exceptions that took down the process](https://github.com/fsharp/FsAutoComplete/pull/938) (thanks @BooksBaum!)

### Changed

- [Update Ionide.LanguageServerProtocol to get new types and fixes](https://github.com/fsharp/FsAutoComplete/pull/948) (thanks @BooksBaum!)
- [Enable several features to be used with untitled/unsaved files](https://github.com/fsharp/FsAutoComplete/pull/949) (thanks @BooksBaum!)
  * Shift+F1 help, Info Panel, Pipeline Hints, and Line Lens all work now for unsaved/untitled loose files
  * This required an API change to the `fsharp/fileParsed` notification - it now returns a URI instead of a string
  * This required an API change to the `fsharp/pipelineHint` request - is is now `{ TextDocument: TextDocumentIdentifier }`

## [0.53.2] - 2022-05-13

### Added
- [Update Fantomas.Client to use new fantomas alpha if present](https://github.com/fsharp/FsAutoComplete/pull/938) (thanks @nojaf!)

## [0.53.1] - 2022-05-01

### Changed

- [Alter logic for showing inlay hints to show fewer hints on parameters](https://github.com/fsharp/FsAutoComplete/pull/9350) (thanks @Booksbaum!)

## [0.53.0] - 2022-04-29

### Added

- [New Codefix: rename parameter to match signature file](https://github.com/fsharp/FsAutoComplete/pull/917) (thanks @Booksbaum!)
- [Config toggles for both kinds of code lenses](https://github.com/fsharp/FsAutoComplete/pull/931)

### Changed

- [Don't trigger inlay hints for typed bindings](https://github.com/fsharp/FsAutoComplete/pull/922)
- [Updated to Ionide.LanguageServerProtocol 0.4.0](https://github.com/fsharp/FsAutoComplete/pull/933)
- [Trigger fewer inlay hints for certain kinds of parameters](https://github.com/fsharp/FsAutoComplete/pull/932)

### Fixed

- Don't hardcode state file to my personal user directory
- [Don't generate state file in an OS-specific way](https://github.com/fsharp/FsAutoComplete/pull/927)
- [ImplementInterface code fix unification and improvements](https://github.com/fsharp/FsAutoComplete/pull/929) (thanks @Booksbaum!)
- [More trigger locations and behavior fixes for the Add Explicit Type to Parameter CodeFix](https://github.com/fsharp/FsAutoComplete/pull/926) (thanks @Booksbaum!)

## [0.52.1] - 2020-04-16

### Changed

- [Updated proj-info to get support for C#/VB projects, as well as .NET SDK workload support](https://github.com/fsharp/FsAutoComplete/pull/920)

## [0.52.0] - 2020-04-14

### Added

- [New notification - `fsharp/testDetected`. This notification is fired per-file when tests are detected for the current file. The data in the payload can be used to run individual tests or groups of tests.](https://github.com/fsharp/FsAutoComplete/pull/893)
- [New endpoint - `fsharp/inlayHints](https://github.com/fsharp/FsAutoComplete/pull/907). This provides support for type annotation and parameter name inlay hints.
- [New codefix - convert erroring single-quoted interpolations to triple-quoted interpolations](https://github.com/fsharp/FsAutoComplete/pull/910)
- [New command-line argument - `--state-directory`. Specified a folder to store workspace-specific FSAC data.](https://github.com/fsharp/FsAutoComplete/pull/913)


### Changed

- [Update to .NET 6](https://github.com/fsharp/FsAutoComplete/pull/903) (Thanks @dsyme!)
- [Update to FCS 41.0.3](https://github.com/fsharp/FsAutoComplete/pull/890)
- [Update to Ionide.ProjInfo 0.58.2 to get fixes around the project loader loop](https://github.com/fsharp/FsAutoComplete/pull/904), [project cache](https://github.com/ionide/proj-info/pull/139), and [legacy project support](https://github.com/ionide/proj-info/pull/131)
- [Completions for types are much better now](https://github.com/fsharp/FsAutoComplete/pull/908) (thanks @tboby!)
- [Completions triggers on the first typed character](https://github.com/fsharp/FsAutoComplete/pull/909) (thanks @tboby!)
- [New CLI Parser with support for auto-completion and nicer help](https://github.com/fsharp/FsAutoComplete/pull/888)

### Fixed

- [Record stub generation works again](https://github.com/fsharp/FsAutoComplete/pull/905)
* The fsautocomplete.netcore.zip file that was previously added to the release announcement on GitHub is back again.
- [Several corner cases around code fixes and many LSP server endpoints](https://github.com/fsharp/FsAutoComplete/pull/911) ([part 2](https://github.com/fsharp/FsAutoComplete/pull/915)) (Thanks @Booksbaum!)

## [0.51.0] - 2022-03-13

### Fixed

- [No longer cause SignatureHelp errors due to errors in text navigation](https://github.com/fsharp/FsAutoComplete/pull/894)

### Added

- [New Codefix: Convert positional DU patterns to named patterns](https://github.com/fsharp/FsAutoComplete/pull/895)

## [0.50.1] - 2022-03-12

### Fixed

- [Fix textDocument/publishDiagnostics sometimes not getting sent](https://github.com/fsharp/FsAutoComplete/pull/887) (Thanks @Booksbaum!)
- [Fix completions in the middle of lines](https://github.com/fsharp/FsAutoComplete/pull/892)

## [0.50.0] - 2022-01-23

### Added

- New release process driven by this Changelog

### Changed

- [Update Fantomas.Client to prefer stable versions](https://github.com/fsharp/FsAutoComplete/pull/880) (Thanks @nojaf)
- [Moved to use the Ionide.LanguageServerProtocol shared nuget package](https://github.com/fsharp/FsAutoComplete/pull/875)

### Fixed
- [Sourcelink's go-to-definition works better on windows for deterministic paths](https://github.com/fsharp/FsAutoComplete/pull/878)
- [Fix missing commas in Info Panel generic type signatures](https://github.com/fsharp/FsAutoComplete/pull/870) (Thanks @jcmrva!)
- [Fix off-by-1 error in the negation-to-subtraction codefix](https://github.com/fsharp/FsAutoComplete/pull/882) (Thanks @jasiozet!)

## [0.49.5] - 2021-12-01

### Added

## [0.49.4] - 2021-11-20

### Added
- BUGFIX: [Fix background service](https://github.com/fsharp/FsAutoComplete/pull/858)
- BUGFIX: [Fix File System](https://github.com/fsharp/FsAutoComplete/pull/860)

## [0.49.3] - 2021-11-19

### Added
- ENHANCEMENT: [Better handling of file typechecking after FCS 40 update](https://github.com/fsharp/FsAutoComplete/pull/857)
- BUGFIX: [Fix regression in cross-project support after FCS 40 update in proj-info](https://github.com/fsharp/FsAutoComplete/pull/857)

## [0.49.2] - 2021-11-16

### Added
- BUGFIX: [Fix probing for dotnet binary locations in the dotnet tool](https://github.com/fsharp/FsAutoComplete/pull/854)

## [0.49.1] - 2021-11-14

### Added
- BUGFIX: [Fix stuck code lenses](https://github.com/fsharp/FsAutoComplete/pull/852) (thanks @beauvankirk!)

## [0.49.0] - 2021-10-29

### Added
- FEATURE: [Support .Net 6 and F# 6](https://github.com/fsharp/FsAutoComplete/pull/846)

## [0.48.2] - 2021-10-27

### Added
- BUGFIX: [Fix Fantomas.Client reference in the fsautocomplete dotnet tool](https://github.com/fsharp/FsAutoComplete/pull/844)

## [0.48.1] - 2021-10-24

### Added
- BUGFIX: [Bump Fantomas.Client to 0.3.1](https://github.com/fsharp/FsAutoComplete/pull/842) (thanks @nojaf!)

## [0.48.0] - 2021-10-23

### Added
- BUGFIX: [update handling of langword and crefs in see xmldoc nodes](https://github.com/fsharp/FsAutoComplete/pull/838)
- BUGFIX: [handle href elements on a, see, and xref xml doc comments](https://github.com/fsharp/FsAutoComplete/pull/839)
- FEATURE: [Use user's managed Fantomas dotnet tool instead of embedding directly into FSAC](https://github.com/fsharp/FsAutoComplete/pull/836) (thanks @nojaf!)

## [0.47.2] - 2021-09-09

### Added
- BUGFIX: [Fix dotnet template rendering on non-english locales](https://github.com/fsharp/FsAutoComplete/pull/826) (thanks @jmiven)
- ENHANCEMENT: [Don't provide completions or tooltips for string literals of all kinds](https://github.com/fsharp/FsAutoComplete/pull/830)
This allows for other extensions to provide completions/hover tooltips for these strings when configured to do so

## [0.47.1] - 2021-08-04

### Added
- BUGFIX: [Handle exceptions from fantomas a bit more safely](https://github.com/fsharp/FsAutoComplete/pull/823)

## [0.47.0] - 2021-07-25

### Added
- BUGFIX: [Fix loading of dotnet new templates](https://github.com/fsharp/FsAutoComplete/pull/815) (thanks @Happypig375)
- BUGFIX: [Fix datatype for workspace/applyEdit request](https://github.com/fsharp/FsAutoComplete/pull/816)
- ENHANCEMENT: [Update Fantomas to 4.5.0 stable](https://github.com/fsharp/FsAutoComplete/pull/813) (thanks @nojaf)
- ENHANCEMENT: [Enable running on .net 6 via rollForward](https://github.com/fsharp/FsAutoComplete/pull/818)
NOTE: if you have both 5.0 and 6.0 SDKs installed, you _must_ launch fsautocomplete by passing the `--fx-version` argument to the dotnet CLI. See [the cli docs](https://docs.microsoft.com/en-us/dotnet/core/tools/dotnet) for more details.

## [0.46.7] - 2021-06-29

### Added
- ENHANCEMENT: [Make the RemoveUnusedBinding codefix work for parameters as well as nested bindings](https://github.com/fsharp/FsAutoComplete/pull/812)

## [0.46.6] - 2021-06-27

### Added
- ENHANCEMENT: [Make the Unused Value analyzer suggest single-underscore discards](https://github.com/fsharp/FsAutoComplete/pull/795) (thanks @pblasucci)
- ENHANCEMENT: [Add new 'Add explicit type annotation' codefix](https://github.com/fsharp/FsAutoComplete/pull/807)
This works for parameters, but not function-typed parameters
- BUGFIX: [Align with LSP protocol around command fields](https://github.com/fsharp/FsAutoComplete/commit/a3f5564ea579767f40cf673595db1efbcf755d85)
Fixes an issue in Ionide-vim (thanks @cannorin)

## [0.46.5] - 2021-06-21

### Added
- ENHANCEMENT: [Add diagnostic code links to Compiler, Linter, and Analyzer diagnostics](https://github.com/fsharp/FsAutoComplete/pull/804)

## [0.46.4] - 2021-06-18

### Added
- ENHANCEMENT: [Reenable FSharpLint linting](https://github.com/fsharp/FsAutoComplete/pull/799)

## [0.46.3] - 2021-06-17

### Added
- ENHANCEMENT: [Update Fantomas dependency to latest prerelease](https://github.com/fsharp/FsAutoComplete/pull/798)

## [0.46.2] - 2021-06-13

### Added
- BUGFIX: fix the dotnet tool packaging to include a missing dependency for code formatting
- BUGFIX: [fix indentation and insert position for unopened namespaces](https://github.com/fsharp/FsAutoComplete/pull/788) (Thanks @Booksbaum)
- ENHANCEMENT: [Render parameters that are functions with parens for readability](https://github.com/fsharp/FsAutoComplete/pull/785)

## [0.46.1] - 2021-06-09

### Added
- Publish the dotnet tool fsautocomplete to nuget. It can be installed with `dotnet tool install fsautocomplete`.

## [0.46.0] - 2021-05-15

### Added
- [Improve memory usage by reducing string array allocations](https://github.com/fsharp/FsAutoComplete/pull/777)
- [Fix fsharp/signature off-by-ones](https://github.com/fsharp/FsAutoComplete/pull/782) (Thanks @mhoogendoorn)
- [Fix analyzer usage](https://github.com/fsharp/FsAutoComplete/pull/783)
- [Add new codefixes](https://github.com/fsharp/FsAutoComplete/pull/784)
- Add missing self-identifier to instance member
- Refactor `typeof<'t>.Name` to `nameof('t)`

## [0.45.4] - 2021-04-30

### Added
- Fix returned tokens in `textDocument/semanticTokens/full` and `textDocument/semanticTokens/range` to no longer return zero-length tokens.

## [0.45.3] - 2021-04-23

### Added
- Improve edgecase detection when
  * finding declarations
  * finding type definitions
  * getting symbol usages
  * checking for inclusion in a file

## [0.45.2] - 2021-04-18

### Added
- Improve overload detection in `textDocument/signatureHelp` for methods

## [0.45.1] - 2021-04-18

### Added
- Fix regression in `textDocument/completion` introduced in 0.45.0

## [0.45.0] - 2021-04-17

### Added
- Update Unused Binding CodeFix to handle more cases
- Enable faster typechecking when signature files are present for a module
  * Happens transparently, but is mutually exclusive with analyzers.
- Refactors around tooltip signature generation
- Fix the display of units of measure in tooltips (`float<m/s>` instead of `float<MeasureInverse<MeasureProduct<.....>>>`)
- Much better experience for signature help for function applications and method calls
- Update the Generate Abstract Class CodeFix to work for abstract classes that aren't defined in F#

## [0.44.0] - 2021-03-15

### Added
- Update to Ionide.ProjInfo 0.51 to prevent workspace init deadlocks

## [0.43.0] - 2021-03-15

### Added
- Fantomas updated to 4.4 stable
- FCS 39 update
- More codefixes!
- Fixed serialization of the FormattingOptions type to prevent server crashes
- Performance enhancements for the BackgroundService

## [0.42.0] - 2021-02-03

### Added
- Many large changes, .Net 5 is required now
- Support for LSP semantic highlighting
- Fantomas upgrade to 4.4.0-beta-003
- FCS 38.0.2 upgrade
- Use Ionide.ProjInfo for the project system instead of the oen built into this repo
- Use local hosted msbuild to crack projects instead of managing builds ourselves

## [0.41.1] - 2020-03-23

### Added
- Fix `PublishDiagnosticsCapabilities` type [#574](https://github.com/fsharp/FsAutoComplete/pull/574) by [@Gastove](https://github.com/Gastove)
- Set defaultDotNetSDKRoot on Linux correctly [#576](https://github.com/fsharp/FsAutoComplete/pull/576) by [@Krzysztof-Cieslak](https://github.com/Krzysztof-Cieslak)

## [0.41.0] - 2020-03-10

### Added
- Rework documentation parser [#446](https://github.com/fsharp/FsAutoComplete/issues/446) by [@MangelMaxime](https://github.com/MangelMaxime)
- Update FAKE integration [#566](https://github.com/fsharp/FsAutoComplete/issues/566) by [@baronfel](https://github.com/baronfel)
- Update FSharp.Analyzers.SDK to 0.4 [#568](https://github.com/fsharp/FsAutoComplete/issues/568) by [@baronfel](https://github.com/baronfel)

## [0.40.1] - 2020-02-28

### Added
- Update to FCS 34.1 ( + all other deps) [#552](https://github.com/fsharp/FsAutoComplete/issues/556) by [@baronfel](https://github.com/baronfel)

## [0.40.0] - 2020-02-19

### Added
- Move Fantomas formatting to Core project [#553](https://github.com/fsharp/FsAutoComplete/issues/553) by [@Krzysztof-Cieslak](https://github.com/Krzysztof-Cieslak)
- Fix return type in signatures in documentation formatter [#554](https://github.com/fsharp/FsAutoComplete/issues/554) by [@Krzysztof-Cieslak](https://github.com/Krzysztof-Cieslak)
- Work around build infrastructure by [@Krzysztof-Cieslak](https://github.com/Krzysztof-Cieslak)
- Allows analyzer paths to be absolute [#555](https://github.com/fsharp/FsAutoComplete/issues/555) by [@Zaid-Ajaj](https://github.com/Zaid-Ajaj)
- Update FSI references version-finding algorithm to probe packs dir as well as runtimes dir [#556](https://github.com/fsharp/FsAutoComplete/issues/556) by [@baronfel](https://github.com/baronfel)
- Update FSharp.Analyzers.SDK to 0.3.0 and make them available only in .Net Core build [#557](https://github.com/fsharp/FsAutoComplete/issues/557) by [@Krzysztof-Cieslak](https://github.com/Krzysztof-Cieslak)

## [0.39.0] - 2020-02-14

### Added

## [0.38.2] - 2020-02-14

### Added

## [0.38.1] - 2019-04-16

### Added
- fix packaging of zip releases [#373](https://github.com/fsharp/FsAutoComplete/issues/373) by [@TOTBWF](https://github.com/TOTBWF)

## [0.38.0] - 2019-04-10

### Added
- upgrade to `FSharp.Compiler.Service` v28.0.0
- upgrade to `FSharpLint.Core` v0.10.8
- include symbolcache `runtimeconfig.json` and `deps.json` to .net core binaries
- add `default.win32manifest` to .net core binaries
- fix to allow run with only .NET Core Runtime 3 installed (previously v2.x was required) [#364](https://github.com/fsharp/FsAutoComplete/issues/364)
- add go-to-implementation command (`symbolimplementation`)

## [0.37.0] - 2019-02-28

### Added
- upgrade to `FSharp.Compiler.Service` v27.0.1
- upgrade to `FSharpLint.Core` v0.10.7

## [0.36.0] - 2019-02-20

### Added
- upgrade to `FSharp.Compiler.Service` v26.0.1 (#338)
- upgrade to `FSharpLint.Core` v0.10.5

## [0.35.0] - 2019-02-19

### Added
- new project parser for old fsproj/fsx based on `Dotnet.ProjInfo`, enabled by default in .NET Core FSAC
- add unused declarations diagnostic
- add simplified names analyzer
- add unused opens analyzer
- styling for XmlDocs and tooltips
- add find type declaration command
- adds autocomplete for external (from unopened namespaces and modules) symbols, provides information where and what `open` statements should be inserted
- add workspaceLoad async command
- add notifications (project loading, etc). In http mode, using websocket
- add generic parameters to tooltips
- include keywords in autocomplete only when needed
- don't autocomplete for comments, strings etc
- add project cache
- watch file changes, to trigger project reloading
- implement record stub generator (#297)
- add background and persistent symbol cache out of process
- use dnspy libs to navigate to decompiled files for external libs (#299)
- fsac .NET runs as 64 bit exe
- add description for '=' symbol (#312)
- fix autocomplete for literal values (#316)
- support keywords in helptext command
- add interface stub generator (#327)
- support `FSharp.Analyzers.SDK` analyzer
- upgrade to `FSharp.Compiler.Service` v25.0.1
- upgrade to `Dotnet.ProjInfo` v0.31.0
- upgrade to `FSharpLint.Core` v0.10.4

## [0.34.0] - 2017-09-13

### Added
- support mixed dotnet langs projects (#173)
- add detailed errors info (#175)
- add hostPID command line arg (#190)
- add workspace peek command (#191)
- fix ci, .net core 2.0 RTM, normalize fsprojs (#197)
- fix linter crash (#206)
- single console app (#212)

## [0.33.0] - 2017-06-13

### Added
- add sdk 2.0 support (#166)

## [0.32.0] - 2017-04-16

### Added
- .NET Core project support

## [0.31.1] - 2017-02-07

### Added
- Allow for inconsistent casing of "Fsharp" when detecting: #149.

## [0.31.0] - 2017-01-27

### Added
- Improvements from downstream ionide fork:
  - support msbuild15, same as preview2
  - Add Background checking
  - Performance updates for find usages
  - Implement GetNamespaceSuggestions
  - Update FSharpLint version
  - Optimize GetNamespaceSuggestions
  - Optimize GetDeclarations
  - Add endpoint for F1 Help
  - ... and more!
- (Some of these features only exposed currently via HTTP interface)

## [0.30.2] - 2016-10-31

### Added
- Add parse errors, tooltips for keywords, and signatures for constructors: #135.

## [0.30.1] - 2016-10-31

### Added
- Invalid release, ignore.

## [0.30.0] - 2016-10-30

### Added
- Add EnclosingEntity and IsAbstract to Declaration contract: #129.
- Merge Ionide changes (#123):
  - Glyphs
  - Update dependencies
  - Lint settings
  - Keyword completion

## [0.29.0] - 2016-07-12

### Added
- Add command for all declarations in known projects: #117.
- cache ProjectResponse, invalidate it if project file's last write time changed: #116.
- Add command to parse all known projects: #115.
- Merge Ionide changes (#110):
  - Naive support for project.json (this probably will be dropped in futture but let's have it now)
  - Better (file) paths normalization across different features
  - Resolve scripts to latest .Net on Windows
  - Make completion faster on Suave
  - Depend on F# 4 (FSharp.Core deployed with application) instead of 4.3.1
- Fix Symboluseproject: #104.

## [0.28.0] - 2016-04-05

### Added
- Backwards-incompatible: Make completions faster by not requiring a parse on each request: #99
- Add `SymbolUseProject` command: #101.
- Add typesig command, that doesn't get Comment data: #73
- Add extraction of xmldoc from other assemblies (from .xml files).

## [0.27.4] - 2016-02-18

### Added
- Normalize paths to source files from projects: #94.

## [0.27.3] - 2016-02-08

### Added
- Set MinThreads to avoid deadlocks on Mono < 4.2.2: #92.

## [0.27.2] - 2016-02-05

### Added
- Upgrade to FCS 2.0.0.4 to fix project cracking with spaces in paths: #91.

## [0.27.1] - 2016-01-26

### Added
- Upgrade to FCS 2.0.0.3 to fix VS2015 project cracking: #89.

## [0.27.0] - 2015-12-08

### Added
- Upgrade to FCS 2.0.0.0-beta and add project cracking verbosity option: #86.
- Add FSharpLint support: #83.

## [0.26.1] - 2015-10-23

### Added
- Switch to depend on FSharp.Core 4.3.1.0: #81.
- Don't output a BOM to standard out: #82

## [0.26.0] - 2015-10-20

### Added
- Fix for uncompiled referenced projects: #78.
- Backwards-incompatible: Framework no longer returned in `project` response.

## [0.25.1] - 2015-10-16

### Added
- Add App.config to FsAutoComplete.Suave release: #76.
- Also for fsautocomplete.exe.

## [0.25.0] - 2015-10-14

### Added
- Add Suave hosting for FSAC: #74.
- Backwards-incompatible: return GlyphName rather than code in
- Declarations message: #75.

## [0.24.1] - 2015-09-11

### Added
- Fix StackOverflowException and encoding issue: #70.

## [0.24.0] - 2015-09-04

### Added
- Backwards-incompatible: do not format help text, leave that to the client, which allows the display to be more semantic. #63 (due to @Krzysztof-Cieslak)

## [0.23.1] - 2015-09-02

### Added
- Fix MSBuild v14 support on non-English systems by avoiding attempting to load *.resources.dll (patch from @ryun).

## [0.23.0] - 2015-08-14

### Added
- Add a new `colorizations <true|false>` command to enable/disable asynchronous provision of colorization information following a parse: #60 (Fixes #44).
-  Newest FSharp.Core is used for type-checking scripts and for projects that do not reference FSharp.Core. Supports F# 3.0, 3.1 and 4.0: #59.
-  If MSBuild v12 is not available, instead try load MSBuild v14. This, together with the previous point, adds support for VS2015-only Windows installs: #57. Fixes: #12 #21 #23 #25 #54.
-  Backwards-incompatible: `compilerlocation` command has changed. Now provides path to best version of msbuild, fsc and fsi on Windows: #23.

## [0.22.0] - 2015-08-06

### Added
- Backwards-incompatible: Symbol use command now includes FileName rather than Filename

## [0.21.1] - 2015-08-06

### Added
- Reduce timeout message from 'error' to 'info'

## [0.21.0] - 2015-08-04

### Added
- Update to FCS 1.4.X (support for F# 4.0): #52
- Automatically reparse F# project files if they are changed on disk: #47

## [0.20.1] - 2015-07-30

### Added
- Fix exception in `symboluse` command: #46.

## [0.20.0] - 2015-07-28

### Added
- Backwards-incompatible changes:
  * Update helptext command to return { Name = ""; Text = "" }. Fixes #35.
  * `project` command response now has 'null' for OutputFile and TargetFramework if a value cannot be determined.
- FSharp.CompilerBinding removed, and used parts absorbed. Fixes #17.
- ScriptCheckerOptions fetched with no timeout, and also stores them. Fixes #18, #28.
- If a .fs file is not in a loaded project, produce an incomplete typecheck environment for it to give basic results.
- Update parsing of project options to include ProjectReferences. Fixes #39.
- Separate parsing of commands, main command loop, and formatting of response message into separate modules.

## [0.19.0] - 2015-06-30

### Added
- Add symboluse command - https://github.com/fsharp/FsAutoComplete/pull/34
- Breaking change: all columns returned are now 1-based. Format of error locations has also changed to be more consistent with other formats.
- Add param completion command - https://github.com/fsharp/FsAutoComplete/pull/30

## [0.18.2] - 2015-06-13

### Added
- Update to FCS 0.0.90 (fix referencing PCL projects) - https://github.com/fsharp/FsAutoComplete/pull/26

## [0.18.1] - 2015-06-09

### Added
- Prevent test assemblies from being included in release archives by avoiding forcing the output directory.

## [0.18.0] - 2015-06-03

### Added
- Adjust for 1-based column indexing - https://github.com/fsharp/FSharp.AutoComplete/pull/13
  * Note that this was previously the intended behaviour, but column indexes were treated as 0-based. Ensure that both line and column indexes sent in commands are 1-based.

## [0.17.0] - 2015-05-31

### Added
- Completion filtering - https://github.com/fsharp/FSharp.AutoComplete/pull/10

## [0.16.0] - 2015-05-28

### Added
- Implement multiple unsaved file checking - https://github.com/fsharp/FSharp.AutoComplete/pull/8

## [0.15.0] - 2015-05-20

### Added
- Add Glyphs to completion responses - https://github.com/fsharp/FSharp.AutoComplete/pull/1
