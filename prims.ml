open Types

(* Applies the named primitive to its arguments. Raises a DRMG error
   if the arguments have the wrong types or the wrong count. *)
let apply_prim (name : string) (args : value list) : value =
  match (name, args) with
  | ("+", [NumV a; NumV b]) -> NumV (a +. b)
  | ("-", [NumV a; NumV b]) -> NumV (a -. b)
  | ("*", [NumV a; NumV b]) -> NumV (a *. b)
  | ("/", [NumV _; NumV 0.0]) -> raise (DrmgError "DRMG: division by zero")
  | ("/", [NumV a; NumV b]) -> NumV (a /. b)
  | ("<=", [NumV a; NumV b]) -> BoolV (a <= b)

  | ("strlen", [StrV s]) -> NumV (float_of_int (String.length s))
  | ("substring", [StrV s; NumV start; NumV stop])
    when Float.is_integer start && Float.is_integer stop
         && 0.0 <= start && start <= stop
         && stop <= float_of_int (String.length s) ->
    StrV (String.sub s (int_of_float start) (int_of_float (stop -. start)))

  | ("equal?", [NumV a; NumV b]) -> BoolV (a = b)
  | ("equal?", [StrV a; StrV b]) -> BoolV (a = b)
  | ("equal?", [BoolV a; BoolV b]) -> BoolV (a = b)
  | ("equal?", [_; _]) -> BoolV false

  | ("error", [v]) -> raise (DrmgError ("DRMG: user-error " ^ serialize v))

  | _ ->
    let given = String.concat " " (List.map serialize args) in
    raise (DrmgError ("DRMG: bad arguments to " ^ name ^ ": " ^ given))

(* The starting environment: true, false, and every primitive. *)
let top_env : env =
  [("true", BoolV true); ("false", BoolV false)]
  @ List.map (fun name -> (name, PrimV name))
      ["+"; "-"; "*"; "/"; "<="; "strlen"; "substring"; "equal?"; "error"]

(* Tests for the primitives and the top-level environment. *)
let () =
  (* Arithmetic, including divide by zero and a non-number. *)
  assert (apply_prim "+" [NumV 1.0; NumV 2.0] = NumV 3.0);
  assert (apply_prim "-" [NumV 5.0; NumV 2.0] = NumV 3.0);
  assert (apply_prim "*" [NumV 4.0; NumV 2.5] = NumV 10.0);
  assert (apply_prim "/" [NumV 9.0; NumV 2.0] = NumV 4.5);
  assert (check_exn (fun () -> apply_prim "/" [NumV 1.0; NumV 0.0]));
  assert (check_exn (fun () -> apply_prim "+" [NumV 1.0; StrV "a"]));
  assert (check_exn (fun () -> apply_prim "+" [NumV 1.0]));

  (* Comparisons. Closures and primitives are never equal. *)
  assert (apply_prim "<=" [NumV 2.0; NumV 2.0] = BoolV true);
  assert (apply_prim "equal?" [NumV 1.0; NumV 1.0] = BoolV true);
  assert (apply_prim "equal?" [StrV "a"; StrV "a"] = BoolV true);
  assert (apply_prim "equal?" [BoolV true; BoolV false] = BoolV false);
  assert (apply_prim "equal?" [PrimV "+"; PrimV "+"] = BoolV false);

  (* Strings, including an out-of-order substring. *)
  assert (apply_prim "strlen" [StrV "hello"] = NumV 5.0);
  assert (apply_prim "substring" [StrV "hello"; NumV 1.0; NumV 4.0] = StrV "ell");
  assert (check_exn (fun () ->
    apply_prim "substring" [StrV "hello"; NumV 3.0; NumV 1.0]));

  (* The error primitive and the top-level environment. *)
  assert (check_exn (fun () -> apply_prim "error" [StrV "oops"]));
  assert (List.assoc "true" top_env = BoolV true);
  assert (List.assoc "+" top_env = PrimV "+");

  print_endline "Prims tests passed!"