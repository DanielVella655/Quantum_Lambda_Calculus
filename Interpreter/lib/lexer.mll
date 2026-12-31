{
open Parser

exception Lex_error of string
}

rule token = parse
  (* spaces and newlines *)
  | [' ' '\t']+              { token lexbuf }
  | "\r\n" | '\n' | '\r'     { Lexing.new_line lexbuf; token lexbuf }

  (* punctuation *)
  | '\\'        { Backslash }
  | '.'         { Period }
  | '<'         { Langle }
  | '>'         { Rangle }
  | '('         { Lparen }
  | ')'         { Rparen }
  | ','         { Comma }
  | '*'         { Star }
  | '='         { Equals }
  | '|'         { Pipe }
  | "->"        { Arrow }

  (* keywords *)
  | "let"       { Let }
  | "in"        { In }
  | "rec"       { Rec }
  | "injl"      { Injl }
  | "injr"      { Injr }
  | "match"     { Match }
  | "with"      { With }
  | "if"        { If }
  | "then"      { Then }
  | "else"      { Else }

  (* strings *)
  | ['a'-'z' 'A'-'Z' '0'-'9']+ as s { Str s }
  | eof                { EOF }
  | _ as c             {
      let p = Lexing.lexeme_start_p lexbuf in
      let column = p.pos_cnum - p.pos_bol + 1 in
      raise (Lex_error (Printf.sprintf
        "Line %d, column %d: unexpected character %C" p.pos_lnum column c))
    }