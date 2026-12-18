module FsAutoComplete.Tests.InactiveCodeTests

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

/// The inactive-code diagnostics at the cursor of an untitled script (INTERACTIVE and EDITING are defined).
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

let private enabledTests state =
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
        #if EDITING
        let alpha = 1
        #elif INTERACTIVE
        let $0beta = 2
        #endif
        """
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

let tests state = testList "InactiveCode" [ enabledTests state; disabledTests state ]
