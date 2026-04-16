(**   Exercise 2: Types and Recursion -- "Mini Expression Tree"
   ================================================================

   Theme: You will define and manipulate a tiny expression tree --
   a miniature version of the AST you will work with in Modules 2-6.
   By the end you will be comfortable with algebraic data types,
   pattern matching, recursion, and Option.

   Run with:  dune exec modules/module0-warmup/exercises/types-and-recursion/starter/main.exe
   ================================================================ *)

(* ----------------------------------------------------------------
   Part 1: Defining the Types

   These are COMPLETE -- do not modify. They mirror the types you
   will see in lib/shared_ast/ast_types.ml starting in Module 2.
   ---------------------------------------------------------------- *)

(** Binary operators. *)
type op =
  | Add  (** + *)
  | Sub  (** - *)
  | Mul  (** * *)

(** Expressions -- a tiny AST. *)
type expr =
  | Num of int           (** integer literal, e.g. 42 *)
  | Var of string        (** variable reference, e.g. "x" *)
  | BinOp of op * expr * expr  (** binary operation, e.g. x + 1 *)

(* ----------------------------------------------------------------
   Part 2: Printing

   Converting an AST back to a readable string is essential for
   debugging. Module 2 has a full ast_printer.ml -- here is a
   simplified version.
   ---------------------------------------------------------------- *)

(** [string_of_op op] returns "+", "-", or "*". *)

let string_of_op (_o : op) : string =
  (* EXERCISE: pattern match on the three op cases *)
  match _o with
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"

(* Wrap your tests in this block *)
let () =
  print_endline "--- Testing string_of_op ---";
  Printf.printf "Add operator: %s\n" (string_of_op Add);
  Printf.printf "Sub operator: %s\n" (string_of_op Sub);
  Printf.printf "Mul operator: %s\n" (string_of_op Mul);

  assert (string_of_op Add = "+");
  assert (string_of_op Sub = "-");
  assert (string_of_op Mul = "*");;

(** [string_of_expr e] returns a fully parenthesized string.
    Examples:
      Num 3           --> "3"
      Var "x"         --> "x"
      BinOp(Add, Num 1, Var "x")  --> "(1 + x)" *)
let rec string_of_expr (e : expr) : string =
  (* EXERCISE: pattern match on Num, Var, BinOp
     Hint: this function needs to be recursive -- add [rec] when ready *)
  match e with
  | Num n -> 
      string_of_int n
      
  | Var x -> 
      x
      
  | BinOp (op, left, right) ->
      (* Recursively call string_of_expr on the children *)
      let s_op = string_of_op op in
      let s_left = string_of_expr left in
      let s_right = string_of_expr right in
      Printf.sprintf "(%s %s %s)" s_left s_op s_right

(* ----------------------------------------------------------------
   Part 3: Tree Metrics
   ---------------------------------------------------------------- *)

(** [count_nodes e] returns the total number of nodes in the tree.
    Num and Var are 1 node each. BinOp is 1 + left + right. *)

let rec count_nodes (e : expr) : int =
  match e with
  | Num _ -> 1
  | Var _ -> 1
  | BinOp (_, left, right) -> 
      1 + count_nodes left + count_nodes right

(** [depth e] returns the depth of the tree. *)
let rec depth (e : expr) : int =
  match e with
  (* Base cases: A single leaf is depth 1 *)
  | Num _ -> 1
  | Var _ -> 1
  (* Recursive case: 1 (current node) + the depth of the tallest branch *)
  | BinOp (_, left, right) ->
      1 + max (depth left) (depth right)

(* ----------------------------------------------------------------
   Part 4: Evaluation with Option

   Evaluating an expression that contains variables is not always
   possible (we don't know their values). We use [int option]:
   - Some n  when evaluation succeeds
   - None    when we hit an unknown variable.

   This pattern foreshadows Module 4's abstract interpretation,
   where "we might not know the exact value" is the norm.
   ---------------------------------------------------------------- *)

(** [eval e] evaluates [e] if it contains no variables. *)
let rec eval (e : expr) : int option =
  match e with
  | Num n -> 
      Some n
      
  | Var _ -> 
      None
      
  | BinOp (op, left, right) ->
      (* Evaluate both sides and match on the resulting pair of options *)
      match (eval left, eval right) with
      | (Some v1, Some v2) ->
          (* If both sides are numbers, perform the operation *)
          (match op with
           | Add -> Some (v1 + v2)
           | Sub -> Some (v1 - v2)
           | Mul -> Some (v1 * v2))
      | _ -> 
          (* If either side returned None, the whole expression is None *)
          None
  (** [eval e] evaluates [e] if it contains no variables. *)
let rec eval (e : expr) : int option =
  match e with
  (* Base case: Numbers wrap in Some *)
  | Num n -> Some n

  (* Base case: Variables cause the whole branch to fail *)
  | Var _ -> None

  (* Recursive case: Evaluate both sides *)
  | BinOp (op, left, right) ->
      match (eval left, eval right) with
      | (Some v1, Some v2) -> 
          (* Both sides succeeded, now apply the operator *)
          (match op with
           | Add -> Some (v1 + v2)
           | Sub -> Some (v1 - v2)
           | Mul -> Some (v1 * v2))
      | _ -> None (* If either side is None, the result is None *)

(* ----------------------------------------------------------------
   Part 5: Tree Transformations
   ---------------------------------------------------------------- *)

let rec substitute (var_name : string) (value : int) (e : expr) : expr =
  match e with
  | Num n -> 
      (* Numbers stay the same *)
      Num n
      
  | Var x -> 
      (* If this is the variable we want, swap it for a Num *)
      if x = var_name then Num value else Var x
      
  | BinOp (op, left, right) ->
      (* Recursively transform the children *)
      BinOp (op, substitute var_name value left, substitute var_name value right)

(** [vars_in e] returns a sorted, deduplicated list of all variable
    names appearing in [e].

    Hint: collect into a list, then use List.sort_uniq. *)
let vars_in (e : expr) : string list =
  let rec collect (e : expr) : string list =
    match e with
    | Num _ -> []
    | Var name -> [name]
    | BinOp (_, left, right) -> 
        (* Join the lists from the left and right branches *)
        collect left @ collect right
  in
  (* Sort and remove duplicates so ["x"; "x"] becomes ["x"] *)
  List.sort_uniq String.compare (collect e)

(** [is_constant e] returns true if [e] contains no Var nodes. *)
let is_constant (e : expr) : bool =
  vars_in e = []

(** [simplify e] performs constant folding: if a BinOp has two Num
    children, replace it with the computed Num.
    Apply recursively (simplify children first, then check).

    Example: BinOp(Add, Num 2, Num 3) --> Num 5 *)
let rec simplify (e : expr) : expr =
  match e with
  | Num _ | Var _ -> e
  | BinOp (op, left, right) ->
      (* 1. Simplify children first (Bottom-up approach) *)
      let l_sim = simplify left in
      let r_sim = simplify right in
      
      (* 2. Check if both simplified children are now Numbers *)
      match (l_sim, r_sim) with
      | (Num v1, Num v2) ->
          (match op with
           | Add -> Num (v1 + v2)
           | Sub -> Num (v1 - v2)
           | Mul -> Num (v1 * v2))
      | _ -> 
          (* If at least one is still a Var, keep the BinOp *)
          BinOp (op, l_sim, r_sim)

(* ================================================================
   Main -- runs all exercises and prints results.
   ================================================================ *)
let () =
  Printf.printf "=== Exercise 2: Types and Recursion ===\n\n";

  (* Sample expressions *)
  let e1 = BinOp (Add, Num 2, Num 3) in
  let e2 = BinOp (Mul, Var "x", BinOp (Add, Num 1, Var "y")) in
  let e3 = BinOp (Sub, BinOp (Add, Num 10, Num 20), Num 5) in

  (* Part 2: Printing *)
  Printf.printf "string_of_expr e1 = %s\n" (string_of_expr e1);
  Printf.printf "string_of_expr e2 = %s\n" (string_of_expr e2);
  Printf.printf "string_of_expr e3 = %s\n\n" (string_of_expr e3);

  (* Part 3: Metrics *)
  Printf.printf "count_nodes e1 = %d\n" (count_nodes e1);
  Printf.printf "count_nodes e2 = %d\n" (count_nodes e2);
  Printf.printf "depth e1 = %d\n" (depth e1);
  Printf.printf "depth e2 = %d\n\n" (depth e2);

  (* Part 4: Evaluation *)
  let print_eval label e =
    match eval e with
    | Some n -> Printf.printf "%s = Some %d\n" label n
    | None   -> Printf.printf "%s = None\n" label
  in
  print_eval "eval e1" e1;
  print_eval "eval e2" e2;
  print_eval "eval e3" e3;
  Printf.printf "\n";

  (* Part 5: Transformations *)
  let e2_sub = substitute "x" 3 e2 in
  Printf.printf "substitute \"x\" 3 e2 = %s\n" (string_of_expr e2_sub);
  print_eval "eval (substitute \"x\" 3 e2)" e2_sub;

  Printf.printf "vars_in e2 = [%s]\n"
    (String.concat "; " (vars_in e2));
  Printf.printf "is_constant e1 = %b\n" (is_constant e1);
  Printf.printf "is_constant e2 = %b\n" (is_constant e2);

  Printf.printf "simplify e3 = %s\n" (string_of_expr (simplify e3));
  Printf.printf "simplify e2 = %s\n" (string_of_expr (simplify e2));

  Printf.printf "\nDone!\n"
