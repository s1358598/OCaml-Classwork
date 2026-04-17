(** CFG Construction Exercises.

    Each function below takes a list of AST statements and returns a CFG
    whose shape matches a specific control-flow pattern.

    Students: implement the functions marked with TODO.

    General approach for each exercise:
    1. Create the basic blocks with [Cfg.create_block].
    2. Put them into a [Cfg.StringMap] keyed by label.
    3. Build the initial [Cfg.cfg] record with entry, exit_label, and blocks.
    4. Use [Cfg.add_edge] to wire up the control flow edges.

    The ENTRY and EXIT blocks are always empty (no statements). *)

open Shared_ast.Ast_types

(** Split a statement list into (before, middle, after) around the first
    statement satisfying [pred].  Raises [Not_found] if none matches. *)
let split_at pred stmts =
  let rec aux before = function
    | [] -> raise Not_found
    | s :: rest when pred s -> (List.rev before, s, rest)
    | s :: rest -> aux (s :: before) rest
  in
  aux [] stmts

(** Build a CFG for straight-line (sequential) code.

    Expected shape:

      ENTRY --> B1 --> EXIT

    All statements go into a single block B1.

    Example input:
      [ Assign ("x", IntLit 1);
        Assign ("y", IntLit 2);
        Assign ("z", BinOp (Add, Var "x", Var "y")) ]

    @param stmts  A flat list of statements with no branches or loops. *)
let build_cfg_sequential (stmts : stmt list) : Cfg.cfg =
  (* 1. Create three blocks *)
  let entry_block = Cfg.create_block "ENTRY" [] in
  let b1_block    = Cfg.create_block "B1"    stmts in
  let exit_block  = Cfg.create_block "EXIT"  [] in

  (* 2. Add them to a StringMap *)
  let blocks =
    Cfg.StringMap.empty
    |> Cfg.StringMap.add "ENTRY" entry_block
    |> Cfg.StringMap.add "B1"    b1_block
    |> Cfg.StringMap.add "EXIT"  exit_block
  in

  (* 3. Build the cfg record *)
  let cfg = { Cfg.entry = "ENTRY"; Cfg.exit_label = "EXIT"; Cfg.blocks } in

  (* 4. Wire edges: ENTRY -> B1 -> EXIT *)
  let cfg = Cfg.add_edge cfg "ENTRY" "B1" in
  let cfg = Cfg.add_edge cfg "B1"    "EXIT" in
  cfg

(** Build a CFG for an if-else branch.

    Expected shape (diamond):

           ENTRY
             |
           B_cond
           /    \
       B_then  B_else
           \    /
           B_join
             |
            EXIT

    The input should contain statements before the if, the if-else
    itself, and statements after the if.

    The condition block B_cond holds any statements that precede the
    If, plus the If statement acts as the branch (but is not placed
    in a block -- only its children are).

    For simplicity, this exercise expects the input to be:
      [ ...pre-if stmts...;
        If (cond, then_stmts, else_stmts);
        ...post-if stmts... ]

    Map them to blocks:
    - B_cond : statements before the If
    - B_then : then_stmts
    - B_else : else_stmts
    - B_join : statements after the If

    @param stmts  Statement list containing exactly one If statement. *)
let build_cfg_ifelse (stmts : stmt list) : Cfg.cfg =
  (* 1. Partition stmts around the If node *)
  let is_if = function If _ -> true | _ -> false in
  let (pre, if_stmt, post) = split_at is_if stmts in

  (* 2. Extract then/else branches *)
  let (then_stmts, else_stmts) =
    match if_stmt with
    | If (_, then_s, else_s) -> (then_s, else_s)
    | _ -> failwith "build_cfg_ifelse: impossible"
  in

  (* 3. Create blocks *)
  let entry_block  = Cfg.create_block "ENTRY"  [] in
  let bcond_block  = Cfg.create_block "B_cond" pre in
  let bthen_block  = Cfg.create_block "B_then" then_stmts in
  let belse_block  = Cfg.create_block "B_else" else_stmts in
  let bjoin_block  = Cfg.create_block "B_join" post in
  let exit_block   = Cfg.create_block "EXIT"   [] in

  (* 4. Build the StringMap *)
  let blocks =
    Cfg.StringMap.empty
    |> Cfg.StringMap.add "ENTRY"  entry_block
    |> Cfg.StringMap.add "B_cond" bcond_block
    |> Cfg.StringMap.add "B_then" bthen_block
    |> Cfg.StringMap.add "B_else" belse_block
    |> Cfg.StringMap.add "B_join" bjoin_block
    |> Cfg.StringMap.add "EXIT"   exit_block
  in

  (* 5. Build the cfg record *)
  let cfg = { Cfg.entry = "ENTRY"; Cfg.exit_label = "EXIT"; Cfg.blocks } in

  (* 6. Wire edges (diamond shape) *)
  let cfg = Cfg.add_edge cfg "ENTRY"  "B_cond" in
  let cfg = Cfg.add_edge cfg "B_cond" "B_then" in
  let cfg = Cfg.add_edge cfg "B_cond" "B_else" in
  let cfg = Cfg.add_edge cfg "B_then" "B_join" in
  let cfg = Cfg.add_edge cfg "B_else" "B_join" in
  let cfg = Cfg.add_edge cfg "B_join" "EXIT"   in
  cfg

(** Build a CFG for a while loop.

    Expected shape:

       ENTRY
         |
       B_pre       (statements before the while)
         |
       B_cond  <---+
       /    \      |
    B_body   \     |
      |       \    |
      +--------+   |
               |
            B_post  (statements after the while)
               |
             EXIT

    More precisely:
      ENTRY -> B_pre -> B_cond -> B_body -> B_cond  (back edge!)
                                  B_cond -> B_post -> EXIT

    @param stmts  Statement list containing exactly one While statement. *)
let build_cfg_while (stmts : stmt list) : Cfg.cfg =
  (* 1. Partition stmts around the While node *)
  let is_while = function While _ -> true | _ -> false in
  let (pre, while_stmt, post) = split_at is_while stmts in

  (* 2. Extract the loop body *)
  let body_stmts =
    match while_stmt with
    | While (_, body) -> body
    | _ -> failwith "build_cfg_while: impossible"
  in

  (* 3. Create blocks *)
  let entry_block  = Cfg.create_block "ENTRY"  [] in
  let bpre_block   = Cfg.create_block "B_pre"  pre in
  let bcond_block  = Cfg.create_block "B_cond" [] in   (* condition is the While guard, block is empty *)
  let bbody_block  = Cfg.create_block "B_body" body_stmts in
  let bpost_block  = Cfg.create_block "B_post" post in
  let exit_block   = Cfg.create_block "EXIT"   [] in

  (* 4. Build the StringMap *)
  let blocks =
    Cfg.StringMap.empty
    |> Cfg.StringMap.add "ENTRY"  entry_block
    |> Cfg.StringMap.add "B_pre"  bpre_block
    |> Cfg.StringMap.add "B_cond" bcond_block
    |> Cfg.StringMap.add "B_body" bbody_block
    |> Cfg.StringMap.add "B_post" bpost_block
    |> Cfg.StringMap.add "EXIT"   exit_block
  in

  (* 5. Build the cfg record *)
  let cfg = { Cfg.entry = "ENTRY"; Cfg.exit_label = "EXIT"; Cfg.blocks } in

  (* 6. Wire edges (with back edge from B_body -> B_cond) *)
  let cfg = Cfg.add_edge cfg "ENTRY"  "B_pre"  in
  let cfg = Cfg.add_edge cfg "B_pre"  "B_cond" in
  let cfg = Cfg.add_edge cfg "B_cond" "B_body" in   (* loop taken *)
  let cfg = Cfg.add_edge cfg "B_cond" "B_post" in   (* loop exit  *)
  let cfg = Cfg.add_edge cfg "B_body" "B_cond" in   (* back edge  *)
  let cfg = Cfg.add_edge cfg "B_post" "EXIT"   in
  cfg
