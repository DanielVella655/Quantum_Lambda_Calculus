open Ast
open Types

module VarMap = Map.Make(String)

type ityp =
| IVar of int (* n represents X_n and avoids confusion with Var strings *)
| IQbit | ITop
| IArrow of ityp * ityp
| IProduct of ityp * ityp
| ISum of ityp * ityp

let rec str_of_ityp t = 
  match t with
  | IVar n -> "~X" ^ string_of_int n
  | IQbit -> "iqbit"
  | IArrow(t1, t2) -> "(" ^ str_of_ityp t1 ^ " => " ^ str_of_ityp t2 ^ ")"
  | ITop -> "i⟙"
  | IProduct(t1, t2) -> "(" ^ str_of_ityp t1 ^ " x " ^ str_of_ityp t2 ^ ")"
  | ISum(t1, t2) -> "(" ^ str_of_ityp t1 ^ " + " ^ str_of_ityp t2 ^ ")"

let rec dagger (t : typ) : ityp =
  match t with
  | TVar n -> IVar n
  | Qbit -> IQbit | Top -> ITop
  | Lpop(t1, t2) -> IArrow(dagger t1, dagger t2)
  | Tensor(t1, t2) -> IProduct(dagger t1, dagger t2)
  | Sum(t1, t2) -> ISum(dagger t1, dagger t2)
  | Exp t' -> dagger t'

let rec club (i : ityp) : typ =
  match i with
  | IVar n -> TVar n
  | IQbit -> Qbit | ITop -> Top
  | IArrow(i1, i2) -> Lpop(club i1, club i2)
  | IProduct(i1, i2) -> Tensor(club i1, club i2)
  | ISum(i1, i2) -> Sum(club i1, club i2)

type icontext = ityp VarMap.t

let dagger_context (c : context) : icontext =
  VarMap.map (fun a -> (dagger a)) c

type ijudgement = ityp judgement

type iderivation = { (* saving whole derivation trees for normalisation *)
  conclusion : ijudgement;
  premises : iderivation list;
}

let normalise_judgement (j : 'a judgement) : 'a judgement =
  let fv = free j.term in
  {j with context = VarMap.filter (fun x _ -> List.mem x fv) j.context}