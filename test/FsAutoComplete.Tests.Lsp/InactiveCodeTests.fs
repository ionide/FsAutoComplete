module FsAutoComplete.Tests.InactiveCodeTests

open System.IO
open Expecto
open FsAutoComplete
open Helpers
open Utils.Server
open Utils.ServerTests
open Utils.TextEdit
open Utils.Utils
open Ionide.LanguageServerProtocol.Types
open Helpers.Expecto.ShadowedTimeouts

let private isInactive (diag: Diagnostic) =
  diag.Source = Some "FSAC"
  && diag.Code = Some(U2.C2 "FSAC0005")
  && diag.Severity = Some DiagnosticSeverity.Hint
  && diag.Tags
     |> Option.map (Array.contains DiagnosticTag.Unnecessary)
     |> Option.defaultValue false

/// The ranges reported inactive, in document order, as (start line, start character, end line, end character).
let private inactiveRanges (diags: Diagnostic array) =
  diags
  |> Array.filter isInactive
  |> Array.map (fun d ->
    int d.Range.Start.Line, int d.Range.Start.Character, int d.Range.End.Line, int d.Range.End.Character)
  |> Array.sort

/// The inactive-code diagnostics at the cursor of an untitled script (INTERACTIVE is defined, COMPILED is not).
let private inactiveAt server sourceWithCursor =
  async {
    let cursor, source =
      sourceWithCursor |> Text.trimTripleQuotation |> Cursor.assertExtractPosition

    let! (doc, diags) = server |> Server.createUntitledDocument source
    use _doc = doc

    return
      diags
      |> Array.filter (fun d -> isInactive d && d.Range |> Range.containsStrictly cursor)
  }

let private expectInactive server sourceWithCursor =
  async {
    let! diags = inactiveAt server sourceWithCursor
    Expect.hasLength diags 1 "The code at the cursor should be reported inactive once"
  }

let private expectActive server sourceWithCursor =
  async {
    let! diags = inactiveAt server sourceWithCursor
    Expect.isEmpty diags "The code at the cursor should not be reported inactive"
  }

let private enabledTests useTransparentCompiler state =
  serverTestList "enabled" state defaultConfigDto None (fun server ->
    [
      testCaseAsync "the branch a script does not take is inactive"
      <| expectInactive
        server
        """
        #if INTERACTIVE
        let alpha = 1
        #else
        let $0beta = 2
        #endif
        """
      testCaseAsync "the branch a script takes is active"
      <| expectActive
        server
        """
        #if INTERACTIVE
        let $0alpha = 1
        #else
        let beta = 2
        #endif
        """
      testCaseAsync "the directives of an active block are active"
      <| expectActive
        server
        """
        #if COMPILED
        let alpha = 1
        #e$0lse
        let beta = 2
        #endif
        """
      testCaseAsync "an elif branch after a taken one is inactive"
      <| expectInactive
        server
        """
        #if INTERACTIVE
        let alpha = 1
        #elif !COMPILED
        let $0beta = 2
        #endif
        """
      // The background compiler defines EDITING when it checks a file; the transparent compiler does not.
      testCaseAsync "the EDITING branch is active only where the compiler defines EDITING"
      <| (if useTransparentCompiler then
            expectInactive
          else
            expectActive)
        server
        """
        #if EDITING
        let $0alpha = 1
        #else
        let beta = 2
        #endif
        """
      testCaseAsync "the branch without EDITING is inactive only where the compiler defines EDITING"
      <| (if useTransparentCompiler then
            expectActive
          else
            expectInactive)
        server
        """
        #if EDITING
        let alpha = 1
        #else
        let $0beta = 2
        #endif
        """
      testCaseAsync "a block is one range from its first to its last token, blank lines included"
      <| async {
        let source =
          Text.trimTripleQuotation
            """
            #if COMPILED
            let alpha = 1

            let beta = 2
            #else
            let gamma = 3
            #if COMPILED
            let delta = 4
            #endif
            #endif
            let epsilon = 5
            """

        let! (doc, diags) = server |> Server.createUntitledDocument source
        use _doc = doc

        Expect.equal
          (inactiveRanges diags)
          [| (1, 0, 3, 12); (7, 0, 7, 13) |]
          "The first branch and the nested block of the second are inactive"
      }
      testCaseAsync "a file without conditional directives has no inactive code"
      <| async {
        let! (doc, diags) =
          server
          |> Server.createUntitledDocument "let text = \"#if COMPILED\"\n// #if COMPILED\nlet alpha = 1\n"

        use _doc = doc
        Expect.isEmpty (inactiveRanges diags) "Directives in a string or a comment switch nothing off"
      }
      testCaseAsync "nested blocks inside an inactive one are inactive"
      <| expectInactive
        server
        """
        #if COMPILED
        #if INTERACTIVE
        let $0alpha = 1
        #endif
        #endif
        let beta = 2
        """
    ])

let private disabledTests state =
  let config =
    { defaultConfigDto with
        InactiveCodeAnalyzer = Some false
    }

  serverTestList "disabled" state config None (fun server ->
    [
      testCaseAsync "nothing is reported when the analyzer is off"
      <| expectActive
        server
        """
        #if COMPILED
        let $0alpha = 1
        #endif
        """
    ])

let private excludedTests state =
  let config =
    { defaultConfigDto with
        InactiveCodeAnalyzerExclusions = Some [| ".*" |]
    }

  serverTestList "excluded" state config None (fun server ->
    [
      testCaseAsync "nothing is reported for an excluded file"
      <| expectActive
        server
        """
        #if COMPILED
        let $0alpha = 1
        #endif
        """
    ])

/// A project that defines FSAC_INACTIVE_CODE_TEST: its files are checked with that symbol and COMPILED.
let private projectTests state =
  let root = Path.Combine(__SOURCE_DIRECTORY__, "TestCases", "InactiveCode")

  serverTestList "project" state defaultConfigDto (Some root) (fun server ->
    [
      testCaseAsync "the symbols of the project decide what is inactive"
      <| async {
        let! (doc, diags) = server |> Server.openDocument "Library.fs"
        use _doc = doc

        Expect.equal
          (inactiveRanges diags)
          [| (5, 0, 5, 18); (11, 0, 11, 19) |]
          "The branches without the project's symbol and without COMPILED are inactive"
      }
    ])

let tests useTransparentCompiler state =
  testList
    "InactiveCode"
    [
      enabledTests useTransparentCompiler state
      disabledTests state
      excludedTests state
      projectTests state
    ]
