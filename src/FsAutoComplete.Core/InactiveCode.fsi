namespace FsAutoComplete

open System.Threading
open FSharp.Compiler.Syntax
open FSharp.Compiler.Text

/// The code that conditional compilation (#if, #elif, #else) switches off.
module InactiveCode =

  /// Whether the lexer met a conditional directive in the file; without one, no code is inactive. The parse tree records
  /// every #if, #elif, #else and #endif, those in skipped code too, and none that a string or a comment holds.
  val hasConditionalDirectives: parseTree: ParsedInput -> bool

  /// <summary>
  /// The ranges of <paramref name="source"/> that the F# lexer skips with <paramref name="defines"/>: the tokens it
  /// colors as inactive code, consecutive ones merged into one range. Directives themselves are active unless an enclosing
  /// block is off, as the compiler sees them.
  /// </summary>
  /// <param name="defines">The conditional symbols the file is checked with, implied ones (COMPILED, INTERACTIVE, EDITING) included.</param>
  /// <param name="langVersion">The language version text of the parsing options, if any.</param>
  /// <param name="fileName">The file, for the ranges and the lexer.</param>
  /// <param name="source">The text of the file.</param>
  /// <param name="cancellationToken">Checked before each line.</param>
  val getInactiveRanges:
    defines: string list ->
    langVersion: string option ->
    fileName: string ->
    source: ISourceText ->
    cancellationToken: CancellationToken ->
      Range array
