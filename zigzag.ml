
(* Fichier principal du compilateur de zigzag *)

open Format
open Lexing
open Typer

let parse_only = ref false
let type_only = ref false

(* Nom du fichier source *)
let ifile = ref ""

let set_file f s = f := s

(* Les options du compilateur que l'on affiche avec --help *)
let options =
  ["--parse-only", Arg.Set parse_only,
   "  Pour ne faire que la phase d'analyse syntaxique";
   "--type-only", Arg.Set type_only,
   "  Pour s'arreter après le typage"]

let usage = "usage: zigzag [option] file.logo"

(* localise une erreur en indiquant la ligne et la colonne *)
let localisation pos =
  let l = pos.pos_lnum in
  let c = pos.pos_cnum - pos.pos_bol + 1 in
  eprintf "File \"%s\", line %d, characters %d-%d:\n" !ifile l (c-1) c

let () =
  Arg.parse options (set_file ifile) usage;
  if !ifile="" then begin eprintf "Aucun fichier à compiler\n@?"; exit 1 end;
  if not (Filename.check_suffix !ifile ".zig") then begin
    eprintf "Le fichier d'entrée doit avoir l'extension .zig\n@?";
    Arg.usage options usage;
    exit 1
  end;


  let f = open_in !ifile in
  let buf = Lexing.from_channel f in


  try
    let p = Parser.file Lexer.token buf in
    close_in f;

    if !parse_only then exit 0;

    let q = Typer.typing p in
    if !type_only then exit 0;

    exit 0; (* production de code pas implémentée *)
  with
    | Lexer.Lexing_error c ->
	localisation (Lexing.lexeme_start_p buf);
	eprintf "Lexical error: %s@." c;
	exit 1
    | Parser.Error ->
	localisation (Lexing.lexeme_start_p buf);
	eprintf "Syntax error@.";
	exit 1
    | Typer.Typing_error s ->
        eprintf "Typing error: %s@." s;
        exit 1
