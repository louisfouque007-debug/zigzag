(* Syntaxe abstraite *)


type binop = Eq | Neq | Lt | Lte | Gt | Gte | Add | Sub | Mul | And | Or

type expr =
  | Econst of Int64.t
  | Evar   of string 
  | Ebinop of binop * expr * expr
  | Enot   of expr 
  | Ecall  of string * expr list
  | Eunreachable

type pos = Lexing.position * Lexing.position

type stmt =
  | Sexpr     of expr 
  | Sreturn   of expr option
  | Svar      of string * string * expr (* name,type,expression *)
  | Sconst    of string * string * expr
  | Sif       of expr * stmt list * stmt list
  | Swhile    of expr * stmt list
  | Sbreak 
  | Scontinue 
  | Sdefer    of stmt list
  | Sblock    of stmt list
  | Sset      of string * expr
  | Sprint    of string * expr list


type param = {
  name : string;
  typ  : string;}


type def = {
  name   : string;
  params : param list; (* arguments *)
  body   : stmt list;
  typ    : string;
  public : bool;}

type std = {
  id  : string;
  f   : string;
  s   : string;}

type file = {
  std  : std;
  defs : def list;}
