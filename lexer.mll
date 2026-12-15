
(* Analyseur lexical *)

{
  open Lexing
  open Parser

  exception Lexing_error of string


  let keywords = Hashtbl.create 14
  let () = List.iter (fun (s,t) -> Hashtbl.add keywords s t)
  [ "break", BREAK;
    "continue", CONTINUE;
    "and", AND;
    "const", CONST;
    "defer", DEFER;
    "else", ELSE;
    "fn", FN;
    "if", IF;
    "or", OR;
    "pub", PUB;
    "return", RETURN;
    "unreachable", UNREACHABLE;
    "var", VAR;
    "while", WHILE ]

  (* TODO write these functions *)
  let parse_int n = 0
  let string_of_list l = ""
}

let digit = ['0'-'9']
let hex_digit = ['0'-'9' 'a'-'f' 'A'-'F']
let letter = ['a'-'z' 'A'-'Z' '_']
let ident = letter (letter | digit)*
let builtin = '@' ident

let integer = ('-'? digit (digit | '_')*)
              | ('-'? "0x" hex_digit (hex_digit | '_')*)

rule token = parse
  | '\n' { Lexing.new_line lexbuf; token lexbuf }
  | [' ' '\t'] { token lexbuf }
  | "//" { line_comment lexbuf }
  | '"' { STRING (string_of_list (string lexbuf)) }
  | '.' { DOT }
  | ',' { COMMA }
  | ':' { COLON }
  | ';' { SEMICOLON }
  | '!' { EXCLAMATION }
  | '(' { LPAR }
  | ')' { RPAR }
  | '{' { LBRACK }
  | '}' { RBRACK }
  | '+' { PLUS }
  | '-' { MINUS }
  | '*' { TIMES }
  | '=' { EQUALS }
  | "==" { IS_EQUAL }
  | "!=" { IS_NEQUAL }
  | '<' { LESS }
  | "<=" { LESS_EQ }
  | ">" { GREATER }
  | ">=" { GREATER_EQ }
  | '_' { UNDERSCORE }
  | ident as s { try Hashtbl.find keywords s with Not_found -> IDENT s }
  | builtin as s { BUILTIN s }
  | integer as n { INT (parse_int n) }
  | eof { EOF }
  | _ { raise (Lexing_error "unexpected character") }

and line_comment = parse
  | '\n' { Lexing.new_line lexbuf; token lexbuf }
  | eof { EOF }
  | _ { line_comment lexbuf }

and string = parse
  | '\n' {raise (Lexing_error "string contains a newline")}
  | eof {raise (Lexing_error "unfinished string")}
  | '"' {[]}
  | "\\\"" {let l = string lexbuf in '"'::l}
  | "\\\\" {let l = string lexbuf in '\\'::l}
  | "\\t" {let l = string lexbuf in '\t'::l}
  | "\\n" {let l = string lexbuf in '\n'::l}
  | '\\' _ {raise (Lexing_error "unrecognised escape sequence")}
  | _ as c {let l = string lexbuf in c::l}
