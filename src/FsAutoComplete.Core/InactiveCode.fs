namespace FsAutoComplete

open System.Threading
open FSharp.Compiler.Syntax
open FSharp.Compiler.Text
open FSharp.Compiler.Tokenization

module InactiveCode =

  let hasConditionalDirectives (parseTree: ParsedInput) =
    match parseTree with
    | ParsedInput.ImplFile file -> not file.Trivia.ConditionalDirectives.IsEmpty
    | ParsedInput.SigFile file -> not file.Trivia.ConditionalDirectives.IsEmpty

  let getInactiveRanges
    (defines: string list)
    (langVersion: string option)
    (fileName: string)
    (source: ISourceText)
    (cancellationToken: CancellationToken)
    : Range array =
    let tokenizer = FSharpSourceTokenizer(defines, Some fileName, langVersion)
    let ranges = ResizeArray<Range>()
    let mutable state = FSharpTokenizerLexState.Initial
    let mutable start: Position option = None
    let mutable finish = Position.pos0

    let flush () =
      match start with
      | Some s ->
        ranges.Add(Range.mkRange fileName s finish)
        start <- None
      | None -> ()

    for line in 0 .. source.GetLineCount() - 1 do
      cancellationToken.ThrowIfCancellationRequested()
      let lineTokenizer = tokenizer.CreateLineTokenizer(source.GetLineString line)
      let mutable scanning = true

      while scanning do
        match lineTokenizer.ScanToken state with
        | Some token, next ->
          state <- next

          if token.ColorClass = FSharpTokenColorKind.InactiveCode then
            if start.IsNone then
              start <- Some(Position.mkPos (line + 1) token.LeftColumn)

            finish <- Position.mkPos (line + 1) (token.RightColumn + 1)
          else
            flush ()
        | None, next ->
          state <- next
          scanning <- false

    flush ()
    ranges.ToArray()
