type var = string

type expr = 
| Const of string 
| Var of var 
| Fun of var * expr
| App of expr * expr
| Pair of expr * expr
| Unit
| LetPair of var * var * expr * expr
| Injl of expr
| Injr of expr
| Match of expr * (var * expr) * (var * expr)
| Rec of var * var * expr * expr

let rec str_of_expr e : string =
  match e with
  | Const c -> c
  | Var v -> v
  | Fun(v, e) -> "λ" ^ v ^ "." ^ str_of_expr e
  | App(e1, e2) -> str_of_expr e1 ^ " " ^ str_of_expr e2
  | Pair(e1, e2) -> "〈" ^ str_of_expr e1 ^ ", " ^ str_of_expr e2 ^ "〉"
  | Unit -> "*"
  | LetPair (v1, v2, e1, e2) -> "let <" ^ v1 ^ ", " ^ v2 ^ "> = " ^ str_of_expr e1 ^ " in " ^ str_of_expr e2
  | Injl e' -> "Injl " ^ str_of_expr e'
  | Injr e' -> "Injr " ^ str_of_expr e'
  | Match (e', (v1, e1), (v2, e2)) ->
    "match " ^ str_of_expr e' ^ " with (" ^ v1 ^ " ↦ " ^ str_of_expr e1 ^ " | " ^ v2 ^ " ↦ " ^ str_of_expr e2 ^ ")"
  | Rec (f, v, e1, e2) -> "let rec " ^ f ^ " " ^ v ^ " = " ^ str_of_expr e1 ^ " in " ^ str_of_expr e2

let counter = ref 0
let new_var v =
  incr counter;
  v ^ "$" ^ string_of_int !counter (* $ ensures freshness from user declared variables since lexer does not accept $ *)

let rec free e : var list =
  match e with
  | Const _ | Unit -> []
  | Var v -> [v]
  | App (e1, e2) | Pair (e1, e2) -> (free e1) @ (free e2)
  | Injl e | Injr e -> free e
  
  | Fun (v, body) -> 
      List.filter (fun x -> x <> v) (free body)
      
  | LetPair (v1, v2, e1, e2) ->
      (free e1) @ 
      (List.filter (fun x -> x <> v1 && x <> v2) (free e2))
      
  | Match (e, (v1, e1), (v2, e2)) ->
      (free e) @ 
      (List.filter (fun x -> x <> v1) (free e1)) @ 
      (List.filter (fun x -> x <> v2) (free e2))
      
  | Rec (f, v, e1, e2) ->
      (List.filter (fun x -> x <> f && x <> v) (free e1)) @
      (List.filter (fun x -> x <> f) (free e2))

(* sub x with y in m *)
let rec substitute (x : var) (y : expr) (m : expr) =
  match m with
  (* x never appears *)
  | Const _ | Unit -> m

  | Var v ->
    if v = x then y else m
    
  | App (e1, e2) ->
    App (substitute x y e1, substitute x y e2)
      
  | Pair (e1, e2) ->
    Pair (substitute x y e1, substitute x y e2)
        
  | Injl e ->
    Injl (substitute x y e)
          
  | Injr e ->
    Injr (substitute x y e)
            
  | Fun (v, body) ->
    (* if x is reused then bind only on the outer function not inside the function 
      -> this approach to shadowing keeps it O(1) instead of O(N) *)
    if v = x then m
    (* else check if v is free and rename if necessary *)
    else (
      let free_vars = free y in
        if (List.mem v free_vars) then (
          let new_x = new_var v in 
          let new_body = substitute v (Var new_x) body in 
            Fun (new_x, substitute x y new_body)
        ) else Fun (v, substitute x y body)
    )

  | LetPair (v1, v2, e1, e2) ->
    (* e1 is in the outer scope so it can be safely updated *)
    let e1' = (substitute x y e1) in
    (* shadowing condition *)
      if x = v1 || x = v2 then 
        LetPair (v1, v2, e1', e2)

    (* check if v1 or v2 are free and rename accordingly *)
      else (
        let free_vars = free y in
        let v1freecheck = List.mem v1 free_vars in
        let v2freecheck = List.mem v2 free_vars in

        if v1freecheck || v2freecheck then (
          let new_v1 = if v1freecheck then new_var v1 else v1 in
          let new_v2 = if v2freecheck then new_var v2 else v2 in
          let new_e2 = substitute v1 (Var new_v1) (substitute v2 (Var new_v2) e2) in
            LetPair (new_v1, new_v2, e1', substitute x y new_e2)
        )

    (* if not free then substitution is safe*)
        else LetPair (v1, v2, e1', substitute x y e2)
      )

  | Match (e, (v1, e1), (v2, e2)) ->
    (* e is in the outer scope so it can be safely updated *)

    let e' = (substitute x y e) in
    let free_vars = free y in
    let v1freecheck = List.mem v1 free_vars in
    let v2freecheck = List.mem v2 free_vars in

    (* rename v1 in e1 if v1 is free in y *)
      let (v1', e1') = (
        if x = v1 then (v1, e1)
        else if v1freecheck then
          let new_v1 = (new_var v1) in
          let new_e1 = substitute v1 (Var new_v1) e1 in
          (new_v1, (substitute x y new_e1))
        else
          (v1, (substitute x y e1))) 
        in
        
    (* rename v2 in e2 if v2 is free in y *)
    let (v2', e2') = (
      if x = v2 then (v2, e2)
      else if v2freecheck then
        let new_v2 = (new_var v2) in
        let new_e2 = substitute v2 (Var new_v2) e2 in
          (new_v2, (substitute x y new_e2))
      else
        (v2, (substitute x y e2))) 
    in

    Match (e', (v1', e1'), (v2', e2'))

  | Rec (f, v, e1, e2) ->
    if x = f then Rec(f, v, e1, e2)
    
    else
      let free_vars = free y in
      let f_freecheck = List.mem f free_vars in
      let v_freecheck = List.mem v free_vars in

      let (f', e1', e2') =
        if f_freecheck then
          let new_f = new_var f in
            (new_f, (substitute f (Var new_f) e1), (substitute f (Var new_f) e2))
        else
          (f, e1, e2)
      in

      let (v', e1'') =
        if x = v then (v, e1')
        else if v_freecheck then
          let new_v = new_var v in
          let new_e1' = (substitute v (Var new_v) e1') in
            (new_v, substitute x y new_e1')
        else
          (v, substitute x y e1')
        in

      Rec (f', v', e1'', (substitute x y e2'))