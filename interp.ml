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

(* Evaluates supported DRMG4 expressions in the given environment.
   Function application is not implemented yet. *)
let rec interp (expr : exprC) (env : env) : value =
  match expr with
  | NumC n -> NumV n

  | StrC text -> StrV text

  | IdC name -> lookup name env

  | LamC (params, body) -> CloV (params, body, env)

  | IfC (condition, then_this, else_that) ->
    (match interp condition env with
     | BoolV true -> interp then_this env
     | BoolV false -> interp else_that env
     | _ -> raise (DrmgError "DRMG: if condition is not a boolean"))

  | AppC _ -> raise (DrmgError "DRMG: function application not implemented")