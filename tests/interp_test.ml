open Types
open Interp

(* Tests for the interpreter cases implemented so far. *)
let () =
  assert (interp (NumC 42.0) [] = NumV 42.0);
  assert (interp (StrC "hello") [] = StrV "hello");

  let example_env = [("x", NumV 10.0)] in
  assert (interp (IdC "x") example_env = NumV 10.0);

  assert (
    interp (LamC (["x"], IdC "x")) example_env
    = CloV (["x"], IdC "x", example_env)
  );

  assert (check_exn (fun () -> interp (IdC "missing") []));

  (* A true condition selects the first branch. *)
  assert (
    interp (IfC (IdC "true", NumC 10.0, NumC 20.0))
      [("true", BoolV true)]
    = NumV 10.0
  );

  (* A false condition selects the second branch. *)
  assert (
    interp (IfC (IdC "false", NumC 10.0, NumC 20.0))
      [("false", BoolV false)]
    = NumV 20.0
  );

  (* A non-boolean condition raises an error. *)
  assert (
    check_exn (fun () ->
      interp (IfC (NumC 5.0, NumC 10.0, NumC 20.0)) [])
  );

  (* The branch that isn't selected is not evaluated. *)
  assert (
    interp (IfC (IdC "true", NumC 10.0, IdC "missing"))
      [("true", BoolV true)]
    = NumV 10.0
  );

  (* Pairs parameters with their corresponding argument values. *)
  assert (
    bind_args ["x"; "y"] [NumV 8.0; StrV "hello"]
    = [("x", NumV 8.0); ("y", StrV "hello")]
  );

  (* No parameters and no arguments is valid. *)
  assert (bind_args [] [] = []);

  (* Too few arguments raises an error. *)
  assert (
    check_exn (fun () -> bind_args ["x"] [])
  );

  (* Too many arguments also raises an error. *)
  assert (
    check_exn (fun () -> bind_args [] [NumV 8.0])
  );

  print_endline "Interpreter tests passed!"