let arrayOfTuples = [| 1, 2 |]
let listOfTuples = [ 1, 2 ]
let listOfStructTuples = [ struct(1, 2) ]
let floatThatShouldHaveGenericReportedInTooltip = 1.
sprintf<System.String> "asd"

/// <summary>
/// My super summary
/// </summary>
/// <param name="c">foo</param>
/// <param name="b">bar</param>
/// <param name="a">baz</param>
/// <returns></returns>
let someFunction (a) (b) (c) = ()
let nestedTuples = (1, ((2, 3), 4))
let nestedStructTuples = 1, struct(2, 3)

type [<Measure>]s
type [<Measure>]m
let distance = 5.<m>
let time = 1.<s>
let speed = distance/time

// The purpose of this function is to test rendering of function parameters that are themselves functions.
// In the before times, `f` would be rendered as `int -> unit` on a single line.
// After the fix, we want `f` to be rendered as `(int -> unit)` on a single line, to emphasize the single-parameter nature of the function parameter
let funcWithFunParam (f: int->unit) (i: int) = ()

/// <summary>does a thing</summary>
/// <param name="f">the inputs</param>
let funcWithTupleParam (f: (int * int)) = snd f, fst f

let funcWithStructTupleParam (f: struct(int * int)) = match f with struct(x, y) -> struct(y, x)


type X() =
    member x.Foo(stuff: (int * int * int)) = match stuff with a, b, c -> a + b + c
    member x.Bar(a,b,c) = a + b + c

let (.>>) x y = x + y

let (^) x y = x + y

let inline add x y = x + y

let result = add 5 5

let mailbox =
  MailboxProcessor<string>.Start(
    fun _ -> async.Return()
  )

type DiscUnionWithCaseOfLabeledTuple =
    | Case1
    | Case2 of string * newlineBefore: bool * newlineAfter: bool

open FSharp.Quotations.Patterns

let testActivePatternSignatureWithSubStringName (expr: Quotations.Expr) =
  match expr with
  | Value (o, t) -> (o, t)
  | _ -> failwith "no value match"
  |> ignore

  match expr with
  | DefaultValue t -> t
  | _ -> failwith "no value match"
  |> ignore

  match expr with
  | ValueWithName t -> t
  | _ -> failwith "no value match"

open System.Runtime.CompilerServices
type IWSAMTest<'e> =
    static abstract member Test : int -> 'e

let testIWSAMTest<'e when IWSAMTest<'e>> () =
  if 42 > 0 then Ok "Worlds Sane"
  else Error ('e.Test 42)

type Awaiter<'Awaiter, 'TResult
    when 'Awaiter :> ICriticalNotifyCompletion
    and 'Awaiter: (member get_IsCompleted: unit -> bool)
    and 'Awaiter: (member GetResult: unit -> 'TResult)> = 'Awaiter

type Awaitable<'Awaitable, 'Awaiter, 'TResult
    when 'Awaitable: (member GetAwaiter: unit -> Awaiter<'Awaiter, 'TResult>)> = 'Awaitable

type Awaitable =
  static member inline GetAwaiter<'Awaitable, 'Awaiter, 'TResult
      when Awaitable<'Awaitable, 'Awaiter, 'TResult>>
      (awaitable: 'Awaitable)
      =
      awaitable.GetAwaiter()

type IWithAndWithoutParamNames =
    abstract member WithParamNames : arg1: int * arg2: float -> string
    abstract member WithoutParamNames : int * string -> int

type TypeAlias = int
type FunctionAlias = int -> int
type FunctionAliasWithGenerics = int -> string -> Result<int, string> option
type GenericTypeAlias<'T> = 'T
type GenericFunctionAlias<'T> = 'T -> 'T -> int -> unit
type TypeAliasTuple = (int * string)
type GenericTypeAliasTuple<'A, 'B> = ('A * 'B * int)
type GenericFunctionTupleAlias<'T> = 'T -> ('T * string)
type StructTupleAlias = (struct (int * string))
type StructFunctionTupleAlias = int -> (struct (int * string))
let functionAliasValue: FunctionAlias = fun _ -> 2

// Nullable reference types (F# 9 | null syntax) — issue #1352
let nullableStringVal: string | null = null
let returnsNullable (s: string) : string | null = null

// Delegate types — hover tooltip regression for issue #627
type NoArgDelegate = delegate of unit -> unit
type SingleArgDelegate = delegate of arg: string -> int
type MultiArgDelegate = delegate of a: string * b: int -> bool
type UnannotatedDelegate = delegate of string -> int

// FSI hash directives — hover tooltip for issue #1225
#nowarn "40"

// Operators that begin or end with a dot, hover shows their documentation at the call site
/// Docs of the operator that begins and ends with a dot
let (.>>.) x y = x + y

/// Docs of the operator that ends with a dot
let (>>.) x y = x + y

/// Docs of the operator that begins with a dot
let (.>>=) x y = x + y

let dotOperatorUsage = 1 >>. 2 .>>. 3 .>>= 4
