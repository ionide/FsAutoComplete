module GoToTests

let z = Definitions.sample_value

let x = Definitions.value_with_type

let v =
  { new Definitions.IInterface with
      member __.C(a) = 123
      member __.D(a) = 123 }

type Abc() =
  interface Definitions.IInterface with
    member __.C(a) = 123
    member __.D(a) = 123

let s = Definitions.generated

let useInterface (i: Definitions.IInterface) = i.C 1

let noInterfaces: Definitions.IInterface list = []

let isInterface (o: obj) = o :? Definitions.IInterface

type IDerived =
  inherit Definitions.IInterface

type IGeneric<'T> =
  abstract member Value: 'T

type GenericImplementation() =
  interface IGeneric<Definitions.IInterface> with
    member _.Value = failwith "not implemented"
