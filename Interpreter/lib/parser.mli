
(* The type of tokens. *)

type token = 
  | With
  | Then
  | Str of (string)
  | Star
  | Rparen
  | Rec
  | Rangle
  | Pipe
  | Period
  | Match
  | Lparen
  | Let
  | Langle
  | Injr
  | Injl
  | In
  | If
  | Equals
  | Else
  | EOF
  | Comma
  | Backslash
  | Arrow

(* This exception is raised by the monolithic API functions. *)

exception Error

(* The monolithic API. *)

val main: (Lexing.lexbuf -> token) -> Lexing.lexbuf -> (Ast.expr)
