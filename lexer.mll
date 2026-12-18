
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

  let parse_int s =
    let n = String.length s in
    assert (n >= 1);
    let i = ref 0 in
    let acc = ref 0L in
    let negative = if s.[0] = '-' then (incr i; true) else false in
    let hex = if (!i + 2 < n && s.[!i] = '0' && s.[!i + 1] = 'x') then (i := !i + 2; true) else false in
    while !i < n do
      if s.[!i] <> '_' then (
        acc := Int64.mul !acc (if hex then 16L else 10L);
        acc := Int64.add !acc
                         (if Char.code s.[!i] <= 57 then
                            Int64.of_int (Char.code s.[!i] - 48)
                          else if Char.code s.[!i] <= 90 then
                            Int64.of_int (Char.code s.[!i] - 65)
                          else
                            Int64.of_int (Char.code s.[!i] - 97 )));
      incr i
    done;
    if negative then (Int64.neg !acc) else !acc

  let string_of_list l = 
    let n = List.length l in
    let arr = Array.make n '\x00' in
    let rec fill_arr i = function
      |  [] -> ()
      | c::q -> arr.(i) <- c; fill_arr (i+1) q
    in fill_arr 0 l;
    String.init n (fun i -> arr.(i))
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
  | "\\\"" {'"'::(string lexbuf)}
  | "\\\\" {'\\'::(string lexbuf)}
  | "\\t" {'\t'::(string lexbuf)}
  | "\\n" {'\n'::(string lexbuf)}
  | '\\' _ {raise (Lexing_error "unrecognised escape sequence")}
  | _ as c {c::(string lexbuf)}
