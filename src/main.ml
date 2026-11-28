open Lang

let parse (s : string) : expr =
  let lexbuf = Lexing.from_string s in
  let ast = Parser.prog Lexer.read lexbuf in
  ast

let file_read (filename : string) : string =
  let input = open_in filename in
  let s = really_input_string input (in_channel_length input) in
  close_in input;
  s

let rec string_of_type (t : arith_type) : string = match t with
  | INT -> "int"
  | BOOL -> "bool"
  | PAIR(t1, t2) -> "(" ^ string_of_type t1 ^ ", " ^ string_of_type t2 ^ ")"
  | FUN(t1, t2) -> "(" ^ string_of_type t1 ^ " -> " ^ string_of_type t2 ^ ")"

let run (filename : string) : bool =
  match file_read filename with
  | exception Sys_error msg ->
    Printf.printf "Error reading file: %s\n" msg;
    false
  | src -> 
    let lexbuf = Lexing.from_string src in
    match Parser.prog Lexer.read lexbuf with
    | exception Parser.Error ->
      Printf.printf "Syntax error in file: %s at character %d\n" 
        filename (Lexing.lexeme_start lexbuf);
    false
    | exception Failure _ ->
      Printf.printf "Lexical error in file: %s at character %d\n" 
      filename (Lexing.lexeme_start lexbuf);
      false
    | ast ->
      match type_of_expr ([], ast) with
      | None ->
        Printf.printf "Type error in file: %s\n" filename;
        false
      | Some t ->
        let m = multistep ast in
        if is_val m then begin
          Printf.printf "%s : %s\n" (string_of_expr m) (string_of_type t);
          true
        end else begin
          Printf.printf "Evaluation error in file: %s\n" filename;
          false
        end
        

          