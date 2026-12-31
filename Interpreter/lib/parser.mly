%{
let word = function
  | "0" -> Ast.Injr Ast.Unit
  | "1" -> Ast.Injl Ast.Unit
  | s when s = "new" || s = "meas"
           || Mathdef.is_1d_gate s || Mathdef.is_2d_gate s -> Ast.Const s
  | s -> Ast.Var s

let fresh () = Ast.new_var "arg"

(* \x y z.M becomes \x.\y.\z.M *)
let abstract params body =
  List.fold_right (fun wrap m -> wrap m) params body
%}

%token <string> Str (* any string of alphanumeric characters *)
%token Langle Rangle Lparen Rparen Period Comma Star Arrow Backslash Equals Pipe (* punctuation *)
%token Let In Rec Injl Injr Match With If Then Else EOF (* keywords *)

%start <Ast.expr> main
%type <Ast.expr> expr application atom tuple_tail
%type <string> name
%type <string * string> pair_pattern
%type <Ast.expr -> Ast.expr> parameter
%type <(Ast.expr -> Ast.expr) list> list(parameter) nonempty_list(parameter)

%%

(* the whole lambda term being parsed, minus EOF *)
main:
  | m = expr EOF { m }

expr:
  (* applications can themselves be expressions *)
  | m = application { m }

  (* lambda functions of one or more binders *)
  | Backslash ps = nonempty_list(parameter) Period body = expr
      { abstract ps body }

  (* let pairs *)
  | Let p = pair_pattern Equals m = expr In n = expr
      { let (x, y) = p in Ast.LetPair (x, y, m, n) }

  (* let * convention *)
  | Let Star Equals m = expr In n = expr
      { Ast.App (Ast.Fun (fresh (), n), m) }

  (* let f y1 ... yn case, where 0 parameters handles the usual let x = M in N *)
  | Let f = name ps = list(parameter) Equals m = expr In n = expr
      { Ast.App (Ast.Fun (f, n), abstract ps m) }

  (* let rec case *)
  | Let Rec f = name x = name ps = list(parameter) Equals m = expr In n = expr
      { Ast.Rec (f, x, abstract ps m, n) }

  (* match case *)
  | Match p = expr With Lparen x = name Arrow m = expr Pipe y = name Arrow n = expr Rparen
      { Ast.Match (p, (x, m), (y, n)) }

  (* if then else convention, where first branch is true since 1 = injl(unit) *)
  | If p = expr Then m = expr Else n = expr
      { let x = fresh () in
        let y = fresh () in
        Ast.Match (p, (x, m), (y, n)) }

application:
  (* since it is left recursive, f x y = (f x) y -> App(App(f, x), y) *)
  | a = atom { a }
  | f = application a = atom { Ast.App (f, a) }

atom:
  (* handles vars and units *)
  | s = Str { word s }
  | Star { Ast.Unit }

  (* drops () and parses tuples as <x1,x2,...> -> Pair(x1, (x2,...)) *)
  | Lparen m = expr Rparen { m }
  | Langle m = expr Comma rest = tuple_tail Rangle
      { Ast.Pair (m, rest) }

  (* if a is an atom, so are Injl a and Injr a *)
  | Injl a = atom { Ast.Injl a }
  | Injr a = atom { Ast.Injr a }

tuple_tail:
  (* if it's not a pair returns as is, otherwise it goes through another level of recursion *)
  (* Pair(x1, (x2, x3, ...)) -> Pair(x1, Pair(x2, Pair(x3,...))) *)
  | m = expr { m }
  | m = expr Comma rest = tuple_tail { Ast.Pair (m, rest) }

name:
  (* in \x.x, the first x is a name and the second is an atom. Rejects names that clash with word function *)
  | s = Str
      { match word s with
        | Ast.Var x -> x
        | _ -> invalid_arg ("Expected a variable name, got " ^ s) }

pair_pattern:
  (* handles when pair appears in a binding position, so x and y must be distinct *)
  | Langle x = name Comma y = name Rangle
      { if x = y then invalid_arg "Pair binders must be distinct" else (x, y) }

parameter:
  (* handles function binders and returns them as function onto the body *)
  (* 3 cases: \x.M; \*.M; \<x,y>.M *)
  | x = name { fun body -> Ast.Fun (x, body) }
  | Star { fun body -> Ast.Fun (fresh (), body) }
  | p = pair_pattern
      { let x, y = p in
        fun body ->
          let z = fresh () in
          Ast.Fun (z, Ast.LetPair (x, y, Ast.Var z, body)) }
