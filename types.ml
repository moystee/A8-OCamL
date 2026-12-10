(* types.ml : shared DRMG4 data definitions *)

(* expressions *)
type exprC =
  | NumC of float
  | IdC of string
  | StrC of string
  | IfC of exprC * exprC * exprC
  | LamC of string list * exprC
  | AppC of exprC * exprC list

(* values; env is an immutable list of bindings *)
type value =
  | NumV of float
  | BoolV of bool
  | StrV of string
  | CloV of string list * exprC * env
  | PrimV of string
and env = (string * value) list

(* every DRMG4 error is raised as this, with "DRMG" in the message *)
exception DrmgError of string

(* serialize: returns the string form of a value *)
let serialize (v : value) : string =
  match v with
  | NumV n ->
    if Float.is_integer n then Printf.sprintf "%.0f" n else string_of_float n
  | BoolV b -> if b then "true" else "false"
  | StrV s -> Printf.sprintf "%S" s
  | CloV _ -> "#<procedure>"
  | PrimV _ -> "#<primop>"

(* serialize tests *)
let () =
  assert (serialize (NumV 34.) = "34");
  assert (serialize (NumV 2.5) = "2.5");
  assert (serialize (BoolV false) = "false");
  assert (serialize (StrV "hi") = "\"hi\"");
  assert (serialize (CloV ([], NumC 1., [])) = "#<procedure>");
  assert (serialize (PrimV "+") = "#<primop>")

(* check_exn: returns true if f raises a DrmgError *)
let check_exn (f : unit -> 'a) : bool =
  match f () with
  | _ -> false
  | exception DrmgError _ -> true

(* check_exn tests *)
let () =
  assert (check_exn (fun () -> raise (DrmgError "DRMG: boom")));
  assert (not (check_exn (fun () -> 1)))