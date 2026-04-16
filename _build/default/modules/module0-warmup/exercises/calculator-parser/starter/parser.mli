
(* The type of tokens. *)

type token = 
  | STAR
  | SLASH
  | RPAREN
  | PLUS
  | MINUS
  | LPAREN
  | INT of (int)
  | IDENT of (string)
  | EOF

(* This exception is raised by the monolithic API functions. *)

exception Error

(* The monolithic API. *)

val program: (Lexing.lexbuf -> token) -> Lexing.lexbuf -> (Ast.expr)
