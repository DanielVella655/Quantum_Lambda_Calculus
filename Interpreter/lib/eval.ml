open Mathdef
open Ast
(* change as req. for testing *)
(* let _ = Random.init(4) *)
let _ = Random.self_init()

type quantum_array = Complex.t array
type state = quantum_array * var list * expr

let init_array : quantum_array = [| {re = 1.0; im = 0.0 } |]
let init_state m : state = (init_array, [], m)

let rec is_value e =
  match e with
  | Const _ | Var _ | Fun _ | Unit -> true
  | Pair (e1, e2) -> is_value e1 && is_value e2
  | Injl e' | Injr e' -> is_value e'
  | _ -> false

let index_of_qubit v l = 
      match (List.find_index (( = ) v) l) with
      | None -> invalid_arg "Specified qubit does not exist"
      | Some i -> i

let str_of_state ((q,l,m) : state) : string =
  let q_list = Array.to_list q in
  let format_complex { Complex.re = a; im = b } =
    Printf.sprintf "%.4f + %.4fi" a b
  in
  let q_f = List.map format_complex q_list in
  let q_str = String.concat "; " q_f in
  let l_str = String.concat "; " l in

  "[ [" ^ q_str ^ "], |" ^ l_str ^ ">, " ^ str_of_expr m ^ "]"

let rec reduce (s : state) : state =
  match s with
  (* classical reduction rules *)
  | (q, l, App (Fun (x, m), v)) when is_value v ->
    let m' = substitute x v m in
      (q, l, m')

  | (q, l, LetPair (x, y, Pair(v, w), n)) when is_value (Pair(v,w)) ->
    let n' = substitute x v n in
    let n'' = substitute y w n' in
      (q, l, n'')

  | (q, l, Match (Injl v, (x, m), (y, n))) when is_value v ->
    let m' = substitute x v m in
      (q, l, m')
    
  | (q, l, Match (Injr w, (x, m), (y, n))) when is_value w ->
    let n' = substitute y w n in
      (q, l, n')

  | (q, l, Rec (f, x, m, n)) ->
    let new_f = Fun(x, Rec(f, x, m, m)) in
    let n' = substitute f new_f n in
      (q, l, n')

  (* quantum reduction rules *)
  | (q, l, App(Const "new", Injr Unit)) ->
    let new_a = new_var "a" in
    let new_q = Mathdef.vec_kron_prod q (Mathdef.q0) in
    let new_l = new_a :: l in
      (new_q, new_l, Var new_a)
  
  | (q, l, App(Const "new", Injl Unit)) ->
    let new_a = new_var "a" in
    let new_q = Mathdef.vec_kron_prod q (Mathdef.q1) in
    let new_l = new_a :: l in
      (new_q, new_l, Var new_a)

  | (q, l, App(Const "meas", Var v)) ->
    (* Q = alpha|Q_0> + beta|Q_1> *)
    let pos = index_of_qubit v l in
    let len = Array.length q in

    (* 1 left shifted by the index of the qubit gives the bit we need to filter by to reconstruct the desired qubit probabilities
        from the state vector (using logical and later) *)
    let mask = 1 lsl pos in

    let (prob_0, prob_1) = (ref 0.0, ref 0.0) in

    for k = 0 to (len - 1) do
      let prob = Complex.norm2 q.(k) in
      if (k land mask = 0) then
        prob_0 := !prob_0 +. prob
      else
        prob_1 := !prob_1 +. prob
      done;

    let roll = Random.float 1.0 in
    let new_q = Array.make len ({ Complex.re = 0.0; im = 0.0 }) in
    
    if roll < !prob_0 || !prob_1 = 0.0 then
      (* Outcome |Q_0> *)
      let alpha = sqrt !prob_0 in
      let c_alpha = {Complex.re = alpha; im = 0.0} in
      for k = 0 to (len - 1) do
        if (k land mask = 0) then
          new_q.(k) <- Complex.div q.(k) c_alpha
        done;
      
      (new_q, l, Injr Unit)

    else
      (* Outcome |Q_1> *)
      let beta = sqrt !prob_1 in
      let c_beta = {Complex.re = beta; im = 0.0} in
      for k = 0 to (len - 1) do
        if (k land mask <> 0) then
          new_q.(k) <- Complex.div q.(k) c_beta
        done;
      
      (new_q, l, Injl Unit)

  | (q, l, App(Const gate, Var v)) when Mathdef.is_1d_gate gate ->
    let pos = index_of_qubit v l in
    let u = Mathdef.get_1d_gate gate in
    let new_q = Mathdef.apply_1d_gate u pos q in
      (new_q, l, Var v)

  | (q, l, App(Const gate, Pair(Var v1, Var v2))) when Mathdef.is_2d_gate gate ->
    let pos1 = index_of_qubit v1 l in
    let pos2 = index_of_qubit v2 l in
    let u = Mathdef.get_2d_gate gate in
    let new_q = Mathdef.apply_2d_gate u (pos1, pos2) q in
      (new_q, l, Pair(Var v1, Var v2))

  (* congruence reduction rules - reducing the second term to a value before reducing the first *)
  | (q, l, App(m, n)) when not (is_value n) ->
    let (q', l', n') = reduce (q, l, n) in
      (q', l', App(m, n'))
  
  | (q, l, App(m, n)) when not (is_value m) ->
    let (q', l', m') = reduce (q, l, m) in
      (q', l', App(m', n))

  | (q, l, Pair(m1, m2)) when not (is_value m2) ->
    let (q', l', m2') = reduce (q, l, m2) in
      (q', l', Pair(m1, m2'))

  | (q, l, Pair(m1, m2)) when not (is_value m1) ->
    let (q', l', m1') = reduce (q, l, m1) in
      (q', l', Pair(m1', m2))

  | (q, l, Injl(m)) when not (is_value m) ->
    let (q', l', m') = reduce (q, l, m) in
      (q', l', Injl(m'))

  | (q, l, Injr(m)) when not (is_value m) ->
    let (q', l', m') = reduce (q, l, m) in
      (q', l', Injr(m'))

  | (q, l, Match(p, (x, m), (y, n))) when not (is_value p) ->
    let (q', l', p') = reduce (q, l, p) in
      (q', l', Match(p', (x, m), (y, n)))

  | (q, l, LetPair(x, y, m, n)) when not (is_value m) ->
    let (q', l', m') = reduce (q, l, m) in
      (q', l', LetPair(x, y, m', n))

  (* escape clause to avoid missing pattern match errors while building *)
  | (q, l, m) -> (q, l, m)

let rec eval (s : state) : state =
  let (q, l, m) = s in
  if is_value m then s
  else
    let s' = reduce s in
    if s = s' then s (* to stop infinite loops on stuck expressions *)
    else eval s'