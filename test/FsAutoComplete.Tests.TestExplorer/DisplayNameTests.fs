/// A test's display name is its name below the parent it hangs off, whichever framework and
/// runner reported it. xUnit and Expecto repeat the names of the enclosing type or test lists
/// in the display name, NUnit and MSTest do not. The cases below are what each runner reported
/// for the same tests.
module DisplayNameTests

open Expecto
open System.Collections.Generic
open FsAutoComplete.TestServer
open FsAutoComplete.TestingPlatform.Client

let private project = "/repo/Tests.fsproj"
let private framework = "net8.0"

let private xunit2Executor = "executor://xunit/VsTestRunner2/netcoreapp"
let private xunit3Executor = "executor://xunit/VsTestRunner3/netcore/"
let private nunitExecutor = "executor://nunit3testexecutor/"
let private expectoExecutor = "executor://yolodev/expecto"

let private vsTestCase executor fullyQualifiedName displayName =
  Microsoft.VisualStudio.TestPlatform.ObjectModel.TestCase(
    fullyQualifiedName,
    System.Uri executor,
    "/repo/bin/Tests.dll",
    DisplayName = displayName,
    Id = System.Guid.NewGuid()
  )

let private ofVsTest executor fullyQualifiedName displayName =
  TestItem.ofVsTestCase project framework (vsTestCase executor fullyQualifiedName displayName)

let private node uid : TestNodeUpdate =
  {
    Uid = uid
    DisplayName = None
    NodeType = Some NodeType.Action
    ExecutionState = None
    ParentUid = None
    Location = None
    MethodIdentifier = None
    Duration = None
    Error = None
    StandardOutput = None
    StandardError = None
    Raw = Dictionary<string, obj>()
  }

/// A test the platform reports with the type that holds it, as every framework probed does.
let private typed uid ns typeName displayName =
  { node uid with
      DisplayName = Some displayName
      MethodIdentifier =
        Some
          {
            Namespace = ns
            TypeName = typeName
            MethodName = Some "Test1"
          }
  }

let private group uid displayName =
  { node uid with
      NodeType = Some NodeType.Group
      DisplayName = Some displayName
  }

let private child uid parentUid displayName =
  { node uid with
      DisplayName = Some displayName
      ParentUid = Some parentUid
  }

let private ofMtp nodes = TestHierarchy.ofMtpNodes project framework nodes |> List.filter _.IsRunnable

let private names (items: TestItem list) = items |> List.map (fun item -> item.FullName, item.DisplayName)

/// Each test's full name, cut where its parent's full name ends, leaves its display name.
let private expectLabelledBelowParent (items: TestItem list) =
  for item in items |> List.filter _.IsRunnable do
    let parent = items |> List.find (fun p -> Some p.Id = item.ParentId)

    Expect.isTrue
      (item.FullName = $"{parent.FullName}.{item.DisplayName}"
       || item.FullName = $"{parent.FullName}+{item.DisplayName}")
      $"'{item.FullName}' is '{parent.FullName}' followed by the label '{item.DisplayName}'"

[<Tests>]
let vsTestDisplayNameTests =
  testList
    "TestItem.ofVsTestCase display names"
    [
      for runner, executor in [ "xUnit v2", xunit2Executor; "xUnit v3", xunit3Executor ] do
        testCase $"an {runner} fact is labelled by its method"
        <| fun _ ->
          let actual = ofVsTest executor "ProbeNs.Tests.My test" "ProbeNs.Tests.My test"

          Expect.equal
            (actual.FullName, actual.DisplayName)
            ("ProbeNs.Tests.My test", "My test")
            "the type is in the full name alone"

        testCase $"an {runner} theory row is labelled by its method and arguments"
        <| fun _ ->
          let actual =
            ofVsTest executor "ProbeNs.Tests.My theory" "ProbeNs.Tests.My theory(n: 1)"

          Expect.equal
            (actual.FullName, actual.DisplayName)
            ("ProbeNs.Tests.My theory.My theory(n: 1)", "My theory(n: 1)")
            "the row hangs off its method and keeps its arguments"

      testCase "an xUnit test in a nested module is labelled by its method"
      <| fun _ ->
        let actual =
          ofVsTest xunit2Executor "ProbeNs.Tests+Inner.Nested test" "ProbeNs.Tests+Inner.Nested test"

        Expect.equal actual.DisplayName "Nested test" "the nested type is in the full name alone"

      testCase "an xUnit display name chosen in the test is kept"
      <| fun _ ->
        let actual = ofVsTest xunit2Executor "ProbeNs.Tests.Adds" "Adds two numbers"

        Expect.equal actual.DisplayName "Adds two numbers" "a name the author chose is not cut"

      testCase "an NUnit label is unchanged"
      <| fun _ ->
        let actual = ofVsTest nunitExecutor "ProbeNs.Tests.My theory(1)" "My theory(1)"

        Expect.equal
          (actual.FullName, actual.DisplayName)
          ("ProbeNs.Tests.My theory(1)", "My theory(1)")
          "NUnit already reports the short name"

      testCase "an Expecto test is labelled by its own name"
      <| fun _ ->
        let actual =
          ofVsTest expectoExecutor "outer.inner.Nested test" "outer.inner.Nested test"

        Expect.equal
          (actual.FullName, actual.DisplayName)
          ("outer.inner.Nested test", "Nested test")
          "the enclosing test lists are in the full name alone"

      testCase "every label is what follows the name of the parent it hangs off"
      <| fun _ ->
        [
          ofVsTest xunit2Executor "ProbeNs.Tests.My test" "ProbeNs.Tests.My test"
          ofVsTest xunit2Executor "ProbeNs.Tests.My theory" "ProbeNs.Tests.My theory(n: 1)"
          ofVsTest xunit2Executor "ProbeNs.Tests+Inner.Nested test" "ProbeNs.Tests+Inner.Nested test"
          ofVsTest xunit2Executor "ProbeNs.Tests.Adds" "Adds two numbers"
          ofVsTest nunitExecutor "ProbeNs.Tests.My theory(1)" "My theory(1)"
          ofVsTest nunitExecutor "ProbeNs.ClassTests.Method test" "Method test"
          ofVsTest expectoExecutor "outer.inner.Nested test" "outer.inner.Nested test"
          ofVsTest expectoExecutor "outer.Contains+separator.characters" "outer.Contains+separator.characters"
        ]
        |> TestHierarchy.withInferredGroupings
        |> expectLabelledBelowParent

      testCase "a result carries the label discovery issued"
      <| fun _ ->
        let discovered =
          vsTestCase xunit2Executor "ProbeNs.Tests.My theory" "ProbeNs.Tests.My theory(n: 1)"

        let result =
          TestResult.ofVsTestResult
            project
            framework
            (Microsoft.VisualStudio.TestPlatform.ObjectModel.TestResult discovered)

        Expect.equal result.TestItem.DisplayName "My theory(n: 1)" "the run shows the label discovery showed"
    ]

[<Tests>]
let mtpDisplayNameTests =
  testList
    "TestHierarchy.ofMtpNodes display names"
    [
      testCase "an xUnit test is labelled by its method and arguments"
      <| fun _ ->
        let actual =
          ofMtp
            [
              typed "u1" None "ProbeNs.Tests" "ProbeNs.Tests.My test"
              typed "u2" None "ProbeNs.Tests" "ProbeNs.Tests.My theory(n: 1)"
              typed "u3" None "ProbeNs.Tests+Inner" "ProbeNs.Tests+Inner.Nested test"
            ]

        Expect.equal
          (names actual)
          [
            "ProbeNs.Tests.My test", "My test"
            "ProbeNs.Tests.My theory(n: 1)", "My theory(n: 1)"
            "ProbeNs.Tests+Inner.Nested test", "Nested test"
          ]
          "the type is in the full name alone"

      testCase "an xUnit test named with separators keeps them in its label"
      <| fun _ ->
        let actual =
          ofMtp [ typed "u1" None "XUnitTests" "XUnitTests.Contains.separator+characters" ]

        Expect.equal
          (names actual)
          [ "XUnitTests.Contains.separator+characters", "Contains.separator+characters" ]
          "only the type is cut from the label"

      testCase "a type reported apart from its namespace is cut from the label"
      <| fun _ ->
        let actual = ofMtp [ typed "u1" (Some "ProbeNs") "Tests" "ProbeNs.Tests.My test" ]

        Expect.equal (names actual) [ "ProbeNs.Tests.My test", "My test" ] "platforms before 2.0 split the type"

      testCase "an NUnit label is unchanged"
      <| fun _ ->
        let actual = ofMtp [ typed "u1" None "ProbeNs.Tests" "My theory(1)" ]

        Expect.equal
          (names actual)
          [ "ProbeNs.Tests.My theory(1)", "My theory(1)" ]
          "NUnit already reports the short name"

      testCase "an Expecto test is labelled by its own name"
      <| fun _ ->
        let actual = ofMtp [ typed "u1" None "outer.inner" "outer.inner.Nested test" ]

        Expect.equal
          (names actual)
          [ "outer.inner.Nested test", "Nested test" ]
          "the enclosing test lists are in the full name alone"

      testCase "a label below a reported parent is kept whole even when it starts with the parent's name"
      <| fun _ ->
        let actual = ofMtp [ group "u1" "Math"; child "u2" "u1" "Math.Add" ]

        Expect.equal
          (names actual)
          [ "Math.Math.Add", "Math.Add" ]
          "an Expecto list named Math.Add below Math is not the list Math"

      testCase "a label below a reported parent that does not repeat it is kept whole"
      <| fun _ ->
        let actual =
          ofMtp [ group "u1" "Math"; child "u2" "u1" "Contains+separator.characters" ]

        Expect.equal
          (names actual)
          [ "Math.Contains+separator.characters", "Contains+separator.characters" ]
          "separators in the test's own name stay"

      testCase "every label is what follows the name of the parent it hangs off"
      <| fun _ ->
        [
          typed "u1" None "ProbeNs.Tests" "ProbeNs.Tests.My test"
          typed "u2" None "ProbeNs.Tests" "ProbeNs.Tests.My theory(n: 1)"
          typed "u3" None "ProbeNs.Tests+Inner" "ProbeNs.Tests+Inner.Nested test"
          typed "u4" None "ProbeNs.ClassTests" "Method test"
          typed "u5" None "outer.inner" "outer.inner.Nested test"
          group "u6" "Math"
          child "u7" "u6" "Math.Add"
          child "u8" "u6" "Contains+separator.characters"
        ]
        |> TestHierarchy.ofMtpNodes project framework
        |> expectLabelledBelowParent

      testCase "a run update carries the label discovery issued"
      <| fun _ ->
        let reported = typed "u1" None "ProbeNs.Tests" "ProbeNs.Tests.My theory(n: 1)"

        let result =
          TestResult.ofMtpNode
            (fun _ -> None)
            project
            framework
            { reported with
                ExecutionState = Some ExecutionState.Passed
            }

        Expect.equal result.TestItem.DisplayName "My theory(n: 1)" "the run shows the label discovery showed"

      testCase "a run that does not report the parents again keeps the full names discovery gave"
      <| fun _ ->
        let discovered =
          [ group "u1" "Math"; child "u2" "u1" "Subtract"; child "u3" "u2" "small" ]

        let expected =
          TestHierarchy.ofMtpNodes project framework discovered
          |> List.find (fun item -> item.DisplayName = "small")

        let running =
          { child "u3" "u2" "small" with
              ExecutionState = Some ExecutionState.InProgress
          }

        let passed =
          { running with
              ExecutionState = Some ExecutionState.Passed
          }

        let active, results =
          MtpRunBatch.map
            (TestItem.ParentNodeInfo.createLookupByMtpId project framework discovered)
            project
            framework
            [ running; passed ]

        Expect.equal active [ expected ] "the started test is the one discovery showed"
        Expect.equal (results |> List.map _.TestItem) [ expected ] "the result is for the test discovery showed"

      testCase "a run without a discovery qualifies its tests by the parents it reports"
      <| fun _ ->
        let passed =
          { child "u2" "u1" "Add" with
              ExecutionState = Some ExecutionState.Passed
          }

        let _, results =
          MtpRunBatch.map Map.empty project framework [ group "u1" "Math"; passed ]

        let added = results |> List.find (fun result -> result.TestItem.DisplayName = "Add")

        Expect.equal added.TestItem.FullName "Math.Add" "the parent in the batch qualifies the test"
    ]
