
module MenhirBasics = struct
  
  exception Error
  
  let _eRR =
    fun _s ->
      raise Error
  
  type token = 
    | STAR
    | SLASH
    | RPAREN
    | PLUS
    | MINUS
    | LPAREN
    | INT of (
# 20 "modules/module0-warmup/exercises/calculator-parser/starter/parser.mly"
       (int)
# 21 "modules/module0-warmup/exercises/calculator-parser/starter/parser.ml"
  )
    | IDENT of (
# 21 "modules/module0-warmup/exercises/calculator-parser/starter/parser.mly"
       (string)
# 26 "modules/module0-warmup/exercises/calculator-parser/starter/parser.ml"
  )
    | EOF
  
end

include MenhirBasics

# 15 "modules/module0-warmup/exercises/calculator-parser/starter/parser.mly"
  
  open Ast

# 38 "modules/module0-warmup/exercises/calculator-parser/starter/parser.ml"

type ('s, 'r) _menhir_state = 
  | MenhirState0 : ('s, _menhir_box_program) _menhir_state
    (** State 0.
        Stack shape : .
        Start symbol: program. *)

  | MenhirState4 : (('s, _menhir_box_program) _menhir_cell1_expr, _menhir_box_program) _menhir_state
    (** State 4.
        Stack shape : expr.
        Start symbol: program. *)


and ('s, 'r) _menhir_cell1_expr = 
  | MenhirCell1_expr of 's * ('s, 'r) _menhir_state * (Ast.expr)

and _menhir_box_program = 
  | MenhirBox_program of (Ast.expr) [@@unboxed]

let _menhir_action_1 =
  fun n ->
    (
# 73 "modules/module0-warmup/exercises/calculator-parser/starter/parser.mly"
                               ( Num n )
# 63 "modules/module0-warmup/exercises/calculator-parser/starter/parser.ml"
     : (Ast.expr))

let _menhir_action_2 =
  fun e1 e2 ->
    (
# 67 "modules/module0-warmup/exercises/calculator-parser/starter/parser.mly"
                              ( BinOp (Add, e1, e2) )
# 71 "modules/module0-warmup/exercises/calculator-parser/starter/parser.ml"
     : (Ast.expr))

let _menhir_action_3 =
  fun a ->
    (
# 69 "modules/module0-warmup/exercises/calculator-parser/starter/parser.mly"
                               ( a )
# 79 "modules/module0-warmup/exercises/calculator-parser/starter/parser.ml"
     : (Ast.expr))

let _menhir_action_4 =
  fun e ->
    (
# 41 "modules/module0-warmup/exercises/calculator-parser/starter/parser.mly"
                 ( e )
# 87 "modules/module0-warmup/exercises/calculator-parser/starter/parser.ml"
     : (Ast.expr))

let _menhir_print_token : token -> string =
  fun _tok ->
    match _tok with
    | EOF ->
        "EOF"
    | IDENT _ ->
        "IDENT"
    | INT _ ->
        "INT"
    | LPAREN ->
        "LPAREN"
    | MINUS ->
        "MINUS"
    | PLUS ->
        "PLUS"
    | RPAREN ->
        "RPAREN"
    | SLASH ->
        "SLASH"
    | STAR ->
        "STAR"

let _menhir_fail : unit -> 'a =
  fun () ->
    Printf.eprintf "Internal failure -- please contact the parser generator's developers.\n%!";
    assert false

include struct
  
  [@@@ocaml.warning "-4-37"]
  
  let rec _menhir_run_1 : type  ttv_stack. ttv_stack -> _ -> _ -> _ -> (ttv_stack, _menhir_box_program) _menhir_state -> _menhir_box_program =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s ->
      let _tok = _menhir_lexer _menhir_lexbuf in
      let n = _v in
      let _v = _menhir_action_1 n in
      let a = _v in
      let _v = _menhir_action_3 a in
      _menhir_goto_expr _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s _tok
  
  and _menhir_goto_expr : type  ttv_stack. ttv_stack -> _ -> _ -> _ -> (ttv_stack, _menhir_box_program) _menhir_state -> _ -> _menhir_box_program =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s _tok ->
      match _menhir_s with
      | MenhirState4 ->
          _menhir_run_5 _menhir_stack _menhir_lexbuf _menhir_lexer _v _tok
      | MenhirState0 ->
          _menhir_run_3 _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s _tok
  
  and _menhir_run_5 : type  ttv_stack. (ttv_stack, _menhir_box_program) _menhir_cell1_expr -> _ -> _ -> _ -> _ -> _menhir_box_program =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer _v _tok ->
      let MenhirCell1_expr (_menhir_stack, _menhir_s, e1) = _menhir_stack in
      let e2 = _v in
      let _v = _menhir_action_2 e1 e2 in
      _menhir_goto_expr _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s _tok
  
  and _menhir_run_3 : type  ttv_stack. ttv_stack -> _ -> _ -> _ -> (ttv_stack, _menhir_box_program) _menhir_state -> _ -> _menhir_box_program =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s _tok ->
      match (_tok : MenhirBasics.token) with
      | PLUS ->
          let _menhir_stack = MenhirCell1_expr (_menhir_stack, _menhir_s, _v) in
          let _menhir_s = MenhirState4 in
          let _tok = _menhir_lexer _menhir_lexbuf in
          (match (_tok : MenhirBasics.token) with
          | INT _v ->
              _menhir_run_1 _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s
          | _ ->
              _eRR ())
      | EOF ->
          let e = _v in
          let _v = _menhir_action_4 e in
          MenhirBox_program _v
      | _ ->
          _eRR ()
  
  let _menhir_run_0 : type  ttv_stack. ttv_stack -> _ -> _ -> _menhir_box_program =
    fun _menhir_stack _menhir_lexbuf _menhir_lexer ->
      let _menhir_s = MenhirState0 in
      let _tok = _menhir_lexer _menhir_lexbuf in
      match (_tok : MenhirBasics.token) with
      | INT _v ->
          _menhir_run_1 _menhir_stack _menhir_lexbuf _menhir_lexer _v _menhir_s
      | _ ->
          _eRR ()
  
end

let program =
  fun _menhir_lexer _menhir_lexbuf ->
    let _menhir_stack = () in
    let MenhirBox_program v = _menhir_run_0 _menhir_stack _menhir_lexbuf _menhir_lexer in
    v
