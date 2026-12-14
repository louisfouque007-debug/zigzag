(* typage de zigzag *)

open Ast

exception Typing_error of string

module Strmap = Map.Make(String)

type typ =
  | Tint
  | Ti64
  | Tu64
  | Tbool
  | Tnoreturn
  | Tvoid

and texpr = {
  desc : texpr_desc;
  typ  : typ;
}

and texpr_desc = 
  | Tconst of int
  | Tvar   of string
  | Tbinop of binop * texpr * texpr
  | Tnot   of texpr
  | Tcall  of string * texpr list
  | Tunreachable

and tstmt =
  | Texpr     of texpr
  | Treturn   of texpr option
  | Tvar      of string * typ * texpr
  | Tconst    of string * typ * texpr
  | Tif       of texpr * tstmt list * tstmt
  | Twhile    of texpr * tstmt list
  | Tbreak
  | Tcontinue
  | Tdefer    of tstmt
  | Tblock    of tstmt list
  | Tset      of string * texpr
  | Tprint    of string * texpr list


and tparam = {
  name : string;
  typ  : typ;}


and tdef = {
  name   : string;
  params : tparam list; (* arguments *)
  body   : tstmt list;
  typ    : typ;
  public : bool; }

and tstd = {
  id : string;
  f  : string;
  s  : string; }

and tfile = {
  std  : tstd;
  defs : tdef list; }

let typ_of_str s =
  if s = "bool" then Tbool
  else if s = "i64" then Ti64
  else if s = "u64" then Tu64
  else if s = "void" then Tvoid
  else if s = "noreturn" then Tnoreturn
  else raise (Typing_error "invalid type")


let rec check_args params args =
  match params, args with
  | [], _ | _, [] -> raise (Failure "")
  | p::params, a::args -> (check_args params args) && p.typ = a.typ

let rec typing (f:file) = 
  { std = {id = f.std.id; f = f.std.f; s = f.std.s};
       defs = snd (type_defs Strmap.empty f.defs)}

and type_defs env l = 
  match l with
  | [] -> env, []
  | d::l -> let (env, d) = typing_def env d in
      let (env, l) = type_defs env l in
      env, d::l

and typing_def env d = 
  let env, params = typing_params env d.params in
  let env, body = typing_block env d.body in
  env, { name   = d.name;
         params = params;
         body   = body;
         typ    = typ_of_str d.typ;
         public = d.public } 

and typing_params env l =
  match l with
  | [] -> env, []
  | param::l -> let env = Strmap.add param.name 0 env in
                let env, l = typing_params env l in
                env, {name = param.name; typ = typ_of_str param.typ}::l

and typing_block env l =
  match l with
  | [] -> env, []
  | stmt::l -> let env, tstmt = typing_stmt env stmt in
               let env, l = typing_block env l in
               env, tstmt::l

and typing_stmt env (s:stmt) =
  match s with
  | Sexpr e -> env, Texpr (typing_expr env e)
  | Sreturn None -> env, Treturn None
  | Sreturn (Some e) -> env, Treturn (Some (typing_expr env e))
  | Svar (name, typ, e) -> (Strmap.add name 0 env), Tvar (name, typ_of_str typ, typing_expr env e)
  | Sconst (name, typ, e) -> (Strmap.add name 0 env), Tconst (name, typ_of_str typ, typing_expr env e)
  | Sif (e, b, s) -> env, Tif (typing_expr env e,
                              snd (typing_block env b),
                              snd (typing_stmt env s))
  | Swhile (e, b) -> env, Twhile (typing_expr env e, snd (typing_block env b))
  | Sbreak -> env, Tbreak
  | Scontinue -> env, Tcontinue
  | Sdefer s -> env, Tdefer (snd (typing_stmt env s))
  | Sblock b -> let env, b = typing_block env b in env, Tblock b
  | Sset (name, e) -> env, Tset (name, typing_expr env e)
  | Sprint (s, args) -> env, Tprint (s, List.map (typing_expr env) args)

and typing_expr env e = 
  match e with
  | Econst n -> {desc = Tconst n; typ = Tint}
  | Evar s -> {desc = Tvar s;
               typ = match Strmap.find_opt s env with
                     | None -> raise (Typing_error "this variable is initialised nowhere")
                     | Some t -> t}
  | Ebinop (op, e1, e2) -> begin
      let e1 = typing_expr env e1 in
      let e2 = typing_expr env e2 in
      match op with
      | And | Or ->
        if e1.typ <> Tbool || e2.typ <> Tbool then
          raise (Typing_error "boolean operator applied to nonboolean inputs")
        else {desc = Tbinop (op, typing_expr env e1, typing_expr env e2); typ = Tbool}
      | Eq | Neq | Lte | Lt | Gte | Gt -> begin
        match e1.desc, e2.desc with
        (* évaluation partielle *)
        | Tconst i, Tconst j ->
          if      op = Eq  then {desc = Tvar (if i =  j then "true" else "false"); typ = Tbool}
          else if op = Neq then {desc = Tvar (if i <> j then "true" else "false"); typ = Tbool}
          else if op = Lte then {desc = Tvar (if i <= j then "true" else "false"); typ = Tbool}
          else if op = Lt  then {desc = Tvar (if i <  j then "true" else "false"); typ = Tbool}
          else if op = Gte then {desc = Tvar (if i >= j then "true" else "false"); typ = Tbool}
          else if op = Gt  then {desc = Tvar (if i >  j then "true" else "false"); typ = Tbool}
        | Tvar v1, Tvar v2 when (v1 = "true" || v1 = "false") &&
                                (v2 = "true" || v2 = "false") &&
                                (op = Eq || op = Neq) -> 
                                if op = Eq then {desc = Tvar (if v1 = v2 then "true" else "false"); typ = Tbool}
                                           else {desc = Tvar (if v1 = v2 then "false" else "true"); typ = Tbool}
        | _ -> 
          if (e1.typ = Tbool && e2.typ = Tbool && (op = Eq || op = Neq)) then
            {desc = Tbinop (op, typing_expr env e1, typing_expr env e2); typ = Tbool}
          else if (e1.typ = Tint && e2.typ = Tint) then
            {desc = Tbinop (op, typing_expr env e1, typing_expr env e2); typ = Tint}
          else if (e1.typ = Ti64 && e2.typ = Tint) ||
                  (e1.typ = Tint && e2.typ = Ti64) ||
                  (e1.typ = Ti64 && e2.typ = Ti64) ||
                  (e1.typ = Tu64 && e2.typ = Tint) ||
                  (e1.typ = Tint && e2.typ = Tu64) ||
                  (e1.typ = Tu64 && e2.typ = Tu64) then
            {desc = Tbinop (op, typing_expr env e1, typing_expr env e2); typ = Tbool}
          else raise (Typing_error ("binary operator applied to incompatible types"))
      end
      | Add, Sub, Mul, Div -> begin
        match e1.desc, e2.desc with
        | Tconst i, Tconst j ->
          if      op = Add then {desc = Tconst (i+j); typ = Tint}
          else if op = Sub then {desc = Tconst (i-j); typ = Tint}
          else if op = Mul then {desc = Tconst (i*j); typ = Tint}
          else                  {desc = Tconst (i/j); typ = Tint}
        | _ -> 
          if     (e1.typ = Ti64 && e2.typ = Tint) ||
                 (e1.typ = Tint && e2.typ = Ti64) ||
                 (e1.typ = Ti64 && e2.typ = Ti64) then
            {desc = Tbinop (op, typing_expr env e1, typing_expr env e2); typ = Ti64}
          else if(e1.typ = Tu64 && e2.typ = Tint) ||
                 (e1.typ = Tint && e2.typ = Tu64) ||
                 (e1.typ = Tu64 && e2.typ = Tu64) then
            {desc = Tbinop (op, typing_expr env e1, typing_expr env e2); typ = Tu64}
          else raise (Typing_error ("binary operator applied to incompatible integer types"))
      end
  end
  | Enot e -> begin
    let e = typing_expr env e in
    match e.desc with
    | Tvar v when v = "true"  -> {desc = Tvar "false", typ = Tbool}
    | Tvar v when v = "false" -> {desc = Tvar "true",  typ = Tbool}
    | _ ->
      if e.typ = Tbool then {desc = Tnot e, typ = Tbool}
      else raise (Typing_error ("boolean operator applied to a nonboolean input"))
  end
  | Ecall (s, args) -> begin
    let args = List.map (typing_expr env) args in
    match Strmap.find_opt s env with
    | None -> raise (Typing_error "tried to call an undefined function")
    | Some (Fun (params, _, typ)) ->
      try
        if check_args params args then {desc = Tcall (s, args); typ = typ}
        else raise (Typing_error "function call with incorrect argument types")
      with Failure _ -> raise (Typing_error "function call with incorrect number of arguments")
  end
  | Eunreachable -> Tunreachable
