(* typing for zigzag *)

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
  | Tall (* for the value "undefined" *)

and tname =
  | Fun of tfun
  | Var of typ * bool (* true if mutable *)

and tfun = {
  typ : typ;
  params : tparam list;
  body : tstmt; }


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
  std : tstd;
  env : tname Strmap.t; }

let typ_of_str s =
  if s = "bool" then Tbool
  else if s = "i64" then Ti64
  else if s = "u64" then Tu64
  else if s = "void" then Tvoid
  else if s = "noreturn" then Tnoreturn
  else raise (Typing_error "invalid type")


let rec check_args (params: tparam list) (args: texpr list) =
  match params, args with
  | [], _ | _, [] -> raise (Failure "")
  | p::params, a::args -> (check_args params args) &&
                          ((p.typ = a.typ) ||
                           ((p.typ = Ti64 || p.typ = Tu64) && a.typ = Tint))

let rec typing (f:file) = 
  { std = {id = f.std.id; f = f.std.f; s = f.std.s};
       env = typing_defs_2 (typing_defs_1 Strmap.empty f.defs) f.defs}

and typing_defs_1 env l = (* adds all the function names to the namespace *)
  match l with
  | [] -> env
  | d::l -> let env = typing_def_1 env d in
      typing_defs_1 env l

and typing_def_1 env d = 
  match Strmap.find_opt d.name env with
  | Some _ -> raise (Typing_error "function definition with the same name as a previous function")
  | None -> Strmap.add d.name (Fun {typ = typ_of_str d.typ; body = Treturn None; params = snd (typing_params env d.params)}) env
    (* Treturn None is a placeholder for the typed body *)

and typing_defs_2 env l = (* types the function bodies *)
  match l with
  | [] -> env
  | d::l -> let env = typing_def_2 env d in
      typing_defs_2 env l

and typing_def_2 env d = 
  let env1 = fst (typing_params env d.params) in
  match Strmap.find_opt d.name env1 with
  | Some (Fun f) ->
    Strmap.add d.name (Fun {typ = f.typ; body = Tblock ( snd(typing_block env d.body false f.typ)); params = f.params}) env
  | _ -> assert false

and typing_params env l =
  match l with
  | [] -> env, []
  | param::l -> begin
    match Strmap.find_opt param.name env with
    | None ->
      let env = Strmap.add param.name (Var(typ_of_str param.typ, false)) env in
      let env, l = typing_params env l in
      env, {name = param.name; typ = typ_of_str param.typ}::l
    | _ -> raise (Typing_error "function parameter has the same name as another preexisting object")
  end

and typing_block env l can_break return_type=
  match l with
  | [] -> env, []
  | stmt::l -> begin
    let env, tstmt = typing_stmt env stmt can_break return_type in
    match tstmt with
    | Treturn _ when l <> [] -> raise (Typing_error "extra statements after a return statement")
    | Tbreak when l <> [] -> raise (Typing_error "extra statements after a break statement")
    | Tcontinue when l <> [] -> raise (Typing_error "extra statements after a continue statement")
    | Texpr e when e.desc = Tunreachable && l <> [] -> raise (Typing_error "extra statements after an unreachable statement")
    | _ ->
      let env, l = typing_block env l can_break return_type in
      env, tstmt::l
  end

and typing_stmt env (s:stmt) can_break return_type=
  match s with
  | Sexpr e -> env, Texpr (typing_expr env e)
  | Sreturn None ->
    if return_type = Tvoid then env, Treturn None
    else raise (Typing_error "empty return statement in a function whose return type is not void")
  | Sreturn (Some e) -> let e = typing_expr env e in
    if (e.typ = Tnoreturn) ||
       (e.typ = Tint && (return_type = Ti64 || return_type = Tu64)) ||
       (e.typ = return_type)
    then env, Treturn (Some (e))
    else raise (Typing_error "returned expression does not match the function's return type")
  | Svar (name, typ, e) -> begin
    match Strmap.find_opt name env with
    | Some _ -> raise (Typing_error "tried to initialise a variable with an aleary assigned name")
    | None ->
      (Strmap.add name (Var(typ_of_str typ, true)) env), Tvar (name, typ_of_str typ, typing_expr env e)
  end
  | Sconst (name, typ, e) -> begin
    match Strmap.find_opt name env with
    | Some _ -> raise (Typing_error "tried to initialise a variable with an aleary assigned name")
    | None ->
      (Strmap.add name (Var(typ_of_str typ, false)) env), Tconst (name, typ_of_str typ, typing_expr env e)
  end
  | Sif (e, b, s) -> env, Tif (typing_expr env e,
                              snd (typing_block env b can_break return_type),
                              snd (typing_stmt env s can_break return_type))
  | Swhile (e, b) -> env, Twhile (typing_expr env e, snd (typing_block env b true return_type))
  | Sbreak ->
    if can_break then env, Tbreak
    else raise (Typing_error "break statement not inside of a loop")
  | Scontinue ->
    if can_break then env, Tcontinue
    else raise (Typing_error "continue statement not inside of a loop")
  | Sdefer s -> env, Tdefer (snd (typing_stmt env s false return_type))
  | Sblock b -> let env, b = typing_block env b can_break return_type in env, Tblock b
  | Sset (name, e) -> env, Tset (name, typing_expr env e)
  | Sprint (s, args) -> env, Tprint (s, List.map (typing_expr env) args)

and typing_expr env e = 
  match e with
  | Econst n -> {desc = Tconst n; typ = Tint}
  | Evar s -> {desc = Tvar s;
               typ = match Strmap.find_opt s env with
                     | None -> raise (Typing_error "tried to access a non-initialised variable")
                     | Some (Fun _) -> raise (Typing_error "tried using a function without calling it")
                     | Some (Var (t, _)) -> t }
  | Ebinop (op, e1, e2) -> begin
      let e1 = typing_expr env e1 in
      let e2 = typing_expr env e2 in
      match op with
      | And | Or ->
        if e1.typ <> Tbool || e2.typ <> Tbool then
          raise (Typing_error "boolean operator applied to nonboolean inputs")
        else {desc = Tbinop (op, e1, e2); typ = Tbool}
      | Eq | Neq | Lte | Lt | Gte | Gt -> begin
        match e1.desc, e2.desc with
        (* évaluation partielle *)
        | Tconst i, Tconst j ->
          if      op = Eq  then {desc = Tvar (if i =  j then "true" else "false"); typ = Tbool}
          else if op = Neq then {desc = Tvar (if i <> j then "true" else "false"); typ = Tbool}
          else if op = Lte then {desc = Tvar (if i <= j then "true" else "false"); typ = Tbool}
          else if op = Lt  then {desc = Tvar (if i <  j then "true" else "false"); typ = Tbool}
          else if op = Gte then {desc = Tvar (if i >= j then "true" else "false"); typ = Tbool}
          else                  {desc = Tvar (if i >  j then "true" else "false"); typ = Tbool}
        | Tvar v1, Tvar v2 when (v1 = "true" || v1 = "false") &&
                                (v2 = "true" || v2 = "false") &&
                                (op = Eq || op = Neq) -> 
                                if op = Eq then {desc = Tvar (if v1 = v2 then "true" else "false"); typ = Tbool}
                                           else {desc = Tvar (if v1 = v2 then "false" else "true"); typ = Tbool}
        | _ -> 
          if (e1.typ = Tbool && e2.typ = Tbool && (op = Eq || op = Neq)) then
            {desc = Tbinop (op, e1, e2); typ = Tbool}
          else if (e1.typ = Tint && e2.typ = Tint) then
            {desc = Tbinop (op, e1, e2); typ = Tint}
          else if (e1.typ = Ti64 && e2.typ = Tint) ||
                  (e1.typ = Tint && e2.typ = Ti64) ||
                  (e1.typ = Ti64 && e2.typ = Ti64) ||
                  (e1.typ = Tu64 && e2.typ = Tint) ||
                  (e1.typ = Tint && e2.typ = Tu64) ||
                  (e1.typ = Tu64 && e2.typ = Tu64) then
            {desc = Tbinop (op, e1, e2); typ = Tbool}
          else raise (Typing_error ("binary operator applied to incompatible types"))
      end
      | Add | Sub | Mul -> begin
        match e1.desc, e2.desc with
        | Tconst i, Tconst j ->
          if      op = Add then {desc = Tconst (i+j); typ = Tint}
          else if op = Sub then {desc = Tconst (i-j); typ = Tint}
          else                  {desc = Tconst (i*j); typ = Tint}
        | _ -> 
          if     (e1.typ = Ti64 && e2.typ = Tint) ||
                 (e1.typ = Tint && e2.typ = Ti64) ||
                 (e1.typ = Ti64 && e2.typ = Ti64) then
            {desc = Tbinop (op, e1, e2); typ = Ti64}
          else if(e1.typ = Tu64 && e2.typ = Tint) ||
                 (e1.typ = Tint && e2.typ = Tu64) ||
                 (e1.typ = Tu64 && e2.typ = Tu64) then
            {desc = Tbinop (op, e1, e2); typ = Tu64}
          else raise (Typing_error ("binary operator applied to incompatible integer types"))
      end
  end
  | Enot e -> begin
    let e = typing_expr env e in
    match e.desc with
    | Tvar v when v = "true"  -> {desc = Tvar "false"; typ = Tbool}
    | Tvar v when v = "false" -> {desc = Tvar "true";  typ = Tbool}
    | _ ->
      if e.typ = Tbool then {desc = Tnot e; typ = Tbool}
      else raise (Typing_error ("boolean operator applied to a nonboolean input"))
  end
  | Ecall (s, args) -> begin
    let args = List.map (typing_expr env) args in
    match Strmap.find_opt s env with
    | None -> raise (Typing_error "tried to call an undefined function")
    | Some (Fun f) -> begin
      try
        if check_args f.params args then {desc = Tcall (s, args); typ = f.typ}
        else raise (Typing_error "function call with incorrect argument types")
      with Failure _ -> raise (Typing_error "function call with incorrect number of arguments")
    end
    | Some _ -> raise (Typing_error "tried calling a non-function object")
  end
  | Eunreachable -> {desc = Tunreachable; typ = Tnoreturn}
