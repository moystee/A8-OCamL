open Types

(* Finds the value associated with a name in the environment. *)
let rec lookup (name : string) (env : env) : value =
  match env with
  | [] ->
      raise (DrmgError ("DRMG: unbound identifier: " ^ name))
  | (bound_name, bound_value) :: rest ->
      if name = bound_name then
        bound_value
      else
        lookup name rest

(* Pairs function parameters with argument values. *)
let rec bind_args (params : string list) (args : value list) : env =
  match params, args with
  | [], [] -> []

  | param :: remaining_params, arg :: remaining_args ->
      (param, arg) :: bind_args remaining_params remaining_args

  | _, _ ->
      raise (DrmgError "DRMG: wrong number of function arguments")

(* Evaluates a DRMG4 expression using the given environment. *)
let rec interp (expr : exprC) (env : env) : value =
  match expr with
  | NumC n ->
      NumV n

  | StrC text ->
      StrV text

  | IdC name ->
      lookup name env

  | LamC (params, body) ->
      CloV (params, body, env)

  | IfC (condition, then_branch, else_branch) ->
    (match interp condition env with
     | BoolV true -> interp then_branch env
     | BoolV false -> interp else_branch env
     | _ -> raise (DrmgError "DRMG: if condition is not a boolean"))

  | AppC _ ->
      failwith "AppC not implemented yet"