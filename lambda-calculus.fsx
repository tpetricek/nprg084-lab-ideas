// Church numerals and Y combinator are a bit challenging
// (but they show it is expressive enough to do things...)
//
// I'm a bit unhappy about using option type (None/Some) in
// reduction as this makes it complicated, but I don't think
// there is a better way

type Term = 
  | Lambda of string * Term
  | Application of Term * Term
  | Variable of string

// Sensible problem - defining substitution

let rec substitute varToSubst substitution original = 
  match original with 
  | Lambda(v, t) when v = varToSubst -> original
  | Lambda(v, t) -> Lambda(v, substitute varToSubst substitution t)
  | Variable(v) when v = varToSubst -> substitution
  | Variable(v) -> original
  | Application(t1, t2) -> Application(substitute varToSubst substitution t1, substitute varToSubst substitution t2) 

// Sensible problem - define pretty printing

let rec format term = 
  match term with 
  | Lambda(x, t) -> $"(fun {x} -> {format t})"
  | Application(t1, t2) -> $"({format t1} {format t2})"
  | Variable x -> x

// Sensible problem - implement reduction

let rec reduce term = 
  match term with 
  | Application(Lambda(v, t1), t2) -> Some(substitute v t2 t1)
  | Application(t1, t2) -> 
      match reduce t1 with 
      | Some t1' -> Some(Application(t1', t2))
      | _ ->
          match reduce t2 with 
          | Some t2' -> Some(Application(t1, t2'))
          | _ -> None
  | Lambda _ | Variable _ -> None    

// Sensible problem - implement reduction (call by value)
let rec reduceCBV term = 
  match term with 
  | Application(Lambda(v, t1), t2) -> 
      match reduceCBV t2 with 
      | Some t2' -> Some(Application(Lambda(v, t1), t2'))
      | _ -> Some(substitute v t2 t1)
  | Application(t1, t2) -> 
      match reduceCBV t1 with 
      | Some t1' -> Some(Application(t1', t2))
      | _ ->
          match reduceCBV t2 with 
          | Some t2' -> Some(Application(t1, t2'))
          | _ -> None
  | Lambda _ | Variable _ -> None    

// Helpers to run all reductions possible

let rec reduceAll term = 
  match reduce term with 
  | Some term -> reduceAll term
  | None -> term

let rec reduceAllCBV term = 
  match reduce term with 
  | Some term -> reduceAll term
  | None -> term

// Small demo

let e = Application(Lambda("x", Variable("x")), Variable("z"))
reduceAll e |> format

// Church encoding of numbers

let rec ntimesf n = 
  if n = 0 then Variable "x"
  else Application(Variable "f", ntimesf (n-1))

let num n = Lambda("f", Lambda("x", ntimesf n))

// Church encoding of a successors

let succ = 
  Lambda("n", Lambda("f", Lambda("x", 
    Application(Variable "f",
      Application(Application(Variable "n", Variable "f"), Variable "x")))))

// Reduce a Church number to 's (s ... (s z))'

let normalize n = Application(Application(n, Variable "s"), Variable "z") |> reduceAll

// These two are the same!

Application(succ, Application(succ, num 0)) |> normalize |> format
num 2 |> normalize |> format

// Y combinator

let fxx = Lambda("x",Application(Variable "f", Application(Variable "x", Variable "x")))
let y = Lambda("f", Application(fxx, fxx))

// Y combinator to create g (.. g (...))

(Application(y, Variable "g"))
|> reduce 
|> Option.bind reduce 
|> Option.bind reduce 
|> Option.bind reduce 
|> Option.bind reduce 
|> Option.bind reduce 
|> Option.bind reduce 
|> Option.bind reduce 
|> Option.bind reduce 

// Argument that does not terminate in CBN

Application(Lambda("x", num 2), (Application(y, Variable "g")))
|> reduceAll
|> normalize
|> format

// Argument that does not terminate in CBB

Application(Lambda("x", num 2), (Application(y, Variable "g")))
|> reduceCBV
|> Option.bind reduceCBV
|> Option.bind reduceCBV
|> Option.bind reduceCBV
|> Option.bind reduceCBV
|> Option.bind reduceCBV
|> Option.bind reduceCBV
|> Option.bind reduceCBV
|> Option.bind reduceCBV
|> Option.map format
