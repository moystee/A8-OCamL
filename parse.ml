print_endline "Hello, world!"

(* expr form *)
type exprC =
  | NumC of float
  | IdC of string
  | StrC of string
  | IfC of exprC * exprC * exprC
  | LamC of string list * exprC
  | AppC of exprC * exprC list


type sexp =

  | NumS of float
  | StrS of string
  | SymS of string
  | ListS of sexp list

(* used to distinguish between a what is an identifier *)
let id (name : string) : bool =
  not (List.mem name ["if"; "="; "local"; "%"; "->"; "in"])

let rec parse (s : sexp) : exprC =
  match s with

  | NumS n ->
      NumC n
  
  | StrS str ->
      StrC str
  
  | SymS name when id name->
      IdC name
  
  | SymS _ ->
      failwith "Not in the identifier list"

  | ListS _ ->
      failwith "Not yet finished"


let () =
  assert (parse (NumS 12.0) = (NumC 12.0));
  assert (parse (NumS 5.4) = (NumC 5.4));
  assert (parse (StrS "Hello") = (StrC "Hello"));
  assert (parse (StrS "There") = (StrC "There"));
  assert (parse (SymS "-") = (IdC "-"));
  assert (parse (SymS "+") = (IdC "+"));


  print_endline "Parser test pasts"
    

