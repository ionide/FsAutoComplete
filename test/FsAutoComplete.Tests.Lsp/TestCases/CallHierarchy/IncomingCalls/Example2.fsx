module Example2 =

    let callee x = x + 1

    let callsTwice () =
        let first = callee 1
        let second = callee 2
        first + second

    let moduleValue = callee 3

    type Caller() =
        member _.Method() =
            let result = callee 4
            result

    let callsFromLambda () =
        let local = fun x -> callee x
        local 5

    type IService =
        abstract Run: int -> int

    type Service() =
        interface IService with
            member _.Run(x) = callee x

    let useService (service: IService) = service.Run 6
