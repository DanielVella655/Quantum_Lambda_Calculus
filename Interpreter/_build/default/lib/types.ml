open Ast
open Mathdef

module VarMap = Map.Make(String)

type typ =
| TVar of int
| Qbit
| Exp of typ          (* ! *)
| Lpop of typ * typ   (* −◯ *)
| Top                 (* ⟙ *)
| Tensor of typ * typ (* ⨂ *)
| Sum of typ * typ    (* ⨁ *)

let bit = Sum(Top, Top)

let const_type (c : string) : typ =
  match c with
  | "new" -> Lpop(bit, Qbit)
  | "meas" -> Lpop(Qbit, Exp bit)
  | s when is_1d_gate s -> Lpop(Qbit, Qbit)
  | s when is_2d_gate s -> Lpop(Tensor(Qbit, Qbit), Tensor(Qbit, Qbit))
  | _ -> failwith "Undefined Const"

let rec str_of_typ t = 
  match t with
  | TVar n -> "X" ^ string_of_int n
  | Qbit -> "qbit"
  | Exp t' -> "!" ^ str_of_typ t'
  | Lpop(t1, t2) -> "(" ^ str_of_typ t1 ^ " −◯ " ^ str_of_typ t2 ^ ")"
  | Top -> "⟙"
  | Tensor(t1, t2) -> "(" ^ str_of_typ t1 ^ " ⨂ " ^ str_of_typ t2 ^ ")"
  | Sum(t1, t2) -> "(" ^ str_of_typ t1 ^ " ⨁ " ^ str_of_typ t2 ^ ")"

(* helper function to drop extra !'s since it is idempotent *)
let rec handle_exp t =
  match t with
  | Exp(Exp(t')) -> Exp(t')
  | _ -> t

let rec subtype typ1 typ2 =
  match (typ1, typ2) with
  (* non-exponential cases *)
  | (TVar n, TVar m) -> n = m
  | (Qbit, Qbit) | (Top, Top) -> true
  | (Tensor(a1, a2), Tensor(b1, b2)) | (Sum(a1, a2), Sum(b1, b2)) -> ((subtype a1 b1) && (subtype a2 b2))
  | (Lpop(a', b), Lpop(a, b')) -> ((subtype a a') && (subtype b b'))

  (* exponential cases *)
  | (Exp(Exp t1), t2) -> subtype (Exp t1) t2
  | (t1, Exp(Exp t2)) -> subtype t1 (Exp t2)
  | (Exp t1, Exp t2) 
  | (Exp t1, t2) -> subtype t1 t2

  (* everything else *)
  | (_, _) -> false


type context = typ VarMap.t (* Var -> Typ (partial) *)

let context_vars (c : context) : var list = (* equivalent to |Δ| *)
  List.map fst (VarMap.bindings c)

let context_extract (c : context) (x : var) : typ option = (* equivalent to Δ(x_i) *)
  VarMap.find_opt x c

let context_union (c1 : context) (c2 : context) : context =
  (* ensures disjoint union of contexts *)
  VarMap.union (fun _ _ _ -> invalid_arg "Contexts are not disjoint") c1 c2

let context_subtype (c1 : context) (c2 : context) : bool =
  VarMap.cardinal c1 = VarMap.cardinal c2 &&
  VarMap.for_all (fun x a -> 
    match VarMap.find_opt x c2 with
    | None -> false
    | Some b -> subtype a b) c1

let context_split (c : context) : context * context = 
  (* splits context into non-duplicable and duplicable - Γ and !Δ *)
  VarMap.partition (fun _ a -> 
    match a with
    | Exp _ -> false
    | _ -> true) c

let context_partition (c : context) (m : expr) : context * context =
  (* splits context into Γ_1 and Γ_2 based on free variables, and adds !Δ back to both *)
  let fv = free(m) in
  let gamma, delta = context_split c in
  let gamma1, gamma2 = VarMap.partition (fun x _ -> List.mem x fv) gamma in 
  (context_union gamma1 delta, context_union gamma2 delta)

type 'a judgement = {
  context : 'a VarMap.t;
  term : expr;
  typ : 'a;
}

type qjudgement = typ judgement

let rec type_check (j : qjudgement) : bool =
  let (c, term, t') = (j.context, j.term, j.typ) in
  let t = handle_exp t' in
  match term with
  (* ⟙ *)
  | Unit -> 
    (match t with
    | Top -> true
    | Exp(Top) -> true
    | _ -> false)

  (* ax_1 *)
  | Var x ->
    (match context_extract c x with
    | None -> false
    | Some a -> subtype a t)

  (* ax_2 *)
  | Const s ->
    subtype (Exp(const_type s)) t

  (* ⨁.I_1 *)
  | Injl m -> 
    (match t with
    | Sum(a,_) -> type_check {context = c; term = m; typ = a}
    | Exp(Sum(a,_)) -> type_check {context = c; term = m; typ = Exp(a)}
    | _ -> false)

  (* ⨁.I_2 *)
  | Injr m -> 
    (match t with
    | Sum(_,b) -> type_check {context = c; term = m; typ = b}
    | Exp(Sum(_,b)) -> type_check {context = c; term = m; typ = Exp(b)}
    | _ -> false)

  (* ⨁.E *)

  (* app *)
  (* | App(m,n) ->
    let  *)

  (* λ_1 & λ_2 *)
  | Fun(x,m) ->
    (match t with
    | Lpop(a,b) -> (
      let c' = VarMap.add x a c in
        type_check {context = c'; term = m; typ = b})

    | Exp(Lpop(a,b)) -> (
      (* gamma is obtained from c\{x} since variable shadowing allows x to be in m, like in λx.x *)
      let gamma, _ = context_split (VarMap.remove x c) in
      let fv = free m in
      let c' = VarMap.add x a c in
        not (List.exists (fun z -> VarMap.mem z gamma) fv) 
        && type_check {context = c'; term = m; typ = b})

    | _ -> false)

  (* ⨂.I *)
  | Pair(m1,m2) ->
    let check_pair a1 a2 = (
      let c1, c2 = context_partition c m1 in
      type_check {context = c1; term = m1; typ = a1} && type_check {context = c2; term = m2; typ = a2})
    in
    (match t with
    | Tensor(a1,a2) -> check_pair a1 a2 
    | Exp(Tensor(a1,a2)) -> check_pair (Exp(a1)) (Exp(a2))

    | _ -> false)

  | _ -> false