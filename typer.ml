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
  | Tnone (* for names that don't correspond to variables, e.g. types *)
  | Tall (* for undefined *)

and tname =
  | Fun of tfun
  | Var of tvar 

and tvar = {
  typ : typ;
  mut: bool;
  mutable set : bool;
  mutable used : bool;
}

and tfun = {
  typ : typ;
  params : tparam list;
  body : tstmt list;
  public : bool; }


and texpr = {
  desc : texpr_desc;
  typ  : typ;
}

and texpr_desc = 
  | Tconst of Int64.t
  | Tvar   of string
  | Tbinop of binop * texpr * texpr
  | Tnot   of texpr
  | Tcall  of string * texpr list
  | Tunreachable

and tstmt=
  | Texpr     of texpr
  | Treturn   of texpr option
  | Tvar      of string * typ * texpr
  | Tconst    of string * typ * texpr
  | Tif       of texpr * tstmt list * tstmt list
  | Twhile    of texpr * tstmt list
  | Tbreak
  | Tcontinue
  | Tdefer    of tstmt list
  | Tblock    of tstmt list
  | Tset      of string * texpr
  | Tprint    of string * texpr list


and tparam = {
  name : string;
  typ  : typ;
}


and tdef = {
  name   : string;
  params : tparam list; (* arguments *)
  body   : tstmt list;
  typ    : typ;
  public : bool;
}

and tfile = tname Strmap.t

let default_env = 
  let rec add env = function
    | [] -> env
    | (s, v)::l -> add (Strmap.add s v env) l
  in add Strmap.empty
    ["std", Var{typ=Tnone; mut=false; set=true; used=true};
     "false", Var{typ=Tbool; mut=false; set=true; used=true};
     "true", Var{typ=Tbool; mut=false; set=true; used=true};
     "undefined", Var{typ=Tall; mut=false; set=true; used=true};
     "void", Var{typ=Tnone; mut=false; set=true; used=true};
     "bool", Var{typ=Tnone; mut=false; set=true; used=true};
     "i64", Var{typ=Tnone; mut=false; set=true; used=true};
     "u64", Var{typ=Tnone; mut=false; set=true; used=true};
     "noreturn", Var{typ=Tnone; mut=false; set=true; used=true};
     "@divTrunc", Fun{typ=Ti64; params=[{name="a"; typ=Ti64}; {name="b"; typ=Ti64}] ; body = [Treturn (Some ({desc=Tconst 0L; typ=Ti64}))]; public = true};
     "@rem", Fun{typ=Ti64; params=[{name="a"; typ=Ti64}; {name="b"; typ=Ti64}] ; body = [Treturn (Some ({desc=Tconst 0L; typ=Ti64}))]; public = true}]

let typ_of_str s =
  if s = "bool" then Tbool
  else if s = "i64" then Ti64
  else if s = "u64" then Tu64
  else if s = "void" then Tvoid
  else if s = "noreturn" then Tnoreturn
  else raise (Typing_error "invalid type")

let print_typ t =
  match t with
  | Tvoid -> print_endline "void"
  | Tint -> print_endline "int"
  | Ti64 -> print_endline "i64"
  | Tu64 -> print_endline "u64"
  | Tbool -> print_endline "bool"
  | Tnoreturn -> print_endline "noreturn"
  | Tnone -> print_endline "none"
  | Tall -> print_endline "all"

let compatible t1 t2 = (* true if a variable of type t1 can be set to an expression of type t2 *)
  (t2 = Tall) ||
  (t2 = Tnoreturn) ||
  (t2 = Tint && (t1 = Ti64 || t1 = Tu64)) ||
  (t1 = t2)


let rec check_args (params: tparam list) (args: texpr list) =
  match params, args with
  | p::params, a::args -> (check_args params args) && compatible p.typ a.typ
  | [], [] -> true
  | _ -> raise (Failure "")

let check_print_args (s:string) (args: texpr list) =
  (* fist we check the types of the expressions to print *)
  List.iter
    (fun (e:texpr) ->
      if not (e.typ = Tint ||
              e.typ = Ti64 ||
              e.typ = Tu64 ||
              e.typ = Tbool)
      then raise (Typing_error "expression to print is not a numerical or boolean type"))
    args;
  (* count the number of {} in s *)
  let c = ref 0
  and i = ref 0
  and n = String.length s in
  while !i < n do
    if s.[!i] = '{' then (
      incr i;
      incr c;
      if !i = n || s.[!i] <> '}' then
        raise (Typing_error "unmatched '{' in a string to print")
    )
    else (
      if s.[!i] = '}' then (
        raise (Typing_error "unmatched '}' in a string to print"))
    );
    incr i
  done;
  if !c <> List.length args then
    raise (Typing_error "incorrect number of arguments given to print")


let rec is_noreturn l =
  match l with
  | [] -> false
  | (Tblock l)::[] -> is_noreturn l
  | (Treturn _)::[] -> true
  | Tbreak::[] -> true
  | Tcontinue::[] -> true
  | (Texpr e)::[] when e.typ = Tnoreturn -> true
  | _::[] -> false
  | _::l -> is_noreturn l





let rec typing (f:file) = 
  if f.std.id <> "std" || f.std.f <> "@import" || f.std.s <> "std" then
    raise (Typing_error "bad importation of standard library");
  let env = typing_defs_2 (typing_defs_1 default_env f.defs) f.defs in
  match Strmap.find_opt "main" env with
  | None -> raise (Typing_error "main function is not defined")
  | Some (Fun f) when not f.public -> raise (Typing_error "main function is not public")
  | _ -> env

and typing_defs_1 env l = (* adds all the function names to the namespace *)
  match l with
  | [] -> env
  | d::l -> let env = typing_def_1 env d in
      typing_defs_1 env l

and typing_def_1 env d = 
  match Strmap.find_opt d.name env with
  | Some _ -> raise (Typing_error "function definition with the same name as a previous function")
  | None -> Strmap.add d.name (Fun {typ = typ_of_str d.typ; body = []; params = snd (typing_params env d.params); public=d.public}) env
    (* [] is a placeholder for the typed body *)

and typing_defs_2 env l = (* types the function bodies *)
  match l with
  | [] -> env
  | d::l -> let env = typing_def_2 env d in
      typing_defs_2 env l

and typing_def_2 env d = 
  let env1 = fst (typing_params env d.params) in
  match Strmap.find_opt d.name env1 with
  | Some (Fun f) ->
    let env2, body = typing_block env1 false f.typ d.body in
    if not (is_noreturn body) && f.typ <> Tvoid then
      raise (Typing_error "body of a function with non-void return type does not end with a statement of type noreturn");
    Strmap.iter (fun name v ->
                  match v with
                  | Var v1 when not (v1.used) && ( Char.code name.[0] > 57 || Char.code name.[0] < 48) -> raise (Typing_error "unused parameter")
                  | _ -> ())
                env2;
    Strmap.add d.name (Fun {typ = f.typ; body = body; params = f.params; public = f.public}) env
  | _ -> assert false

and typing_params env l =
  match l with
  | [] -> env, []
  | param::l -> begin
    match Strmap.find_opt param.name env with
    | None ->
      let env = Strmap.add param.name (Var{typ=typ_of_str param.typ; mut=false; set=true; used=false}) env in
      let env, l = typing_params env l in
      env, {name = param.name; typ = typ_of_str param.typ}::l
    | _ -> raise (Typing_error "function parameter has the same name as another function or parameter")
  end

and typing_block env can_break return_type l =
  let env1, l = typing_block_aux env can_break return_type l in
  Strmap.iter
  (fun name v ->
    if not (Strmap.mem name env) && (Char.code name.[0] < 48 || Char.code name.[0] > 57)then
    match v with
    | Var v1 when not v1.set && v1.mut ->
      raise (Typing_error "mutable variable never modified")
    | Var v1 when not v1.used ->
      if v1.mut then
        raise (Typing_error "unused variable")
      else
        raise (Typing_error "unused constant")
    | _ -> () )
  env1;
  env1, l

and typing_block_aux env can_break return_type l =
  (* returns (env, tstmt, bool), where bool is true if the block is of type noreturn*)
  match l with
  | [] -> env, []
  | stmt::l -> begin
    let env, tstmt = typing_stmt env can_break return_type stmt in
    match tstmt with
    | Treturn _ | Tbreak | Tcontinue ->
      if l <> [] then (
        if tstmt = Tbreak then
          raise (Typing_error "extra statements after a break statement")
        else if tstmt = Tcontinue then
          raise (Typing_error "extra statements after a continue statement")
        else
          raise (Typing_error "extra statements after a return statement") )
      else env, [tstmt]
    | Texpr e when e.desc = Tunreachable && l <> [] ->
      if l <> [] then
        raise (Typing_error "extra statements after an unreachable statement")
      else env, [tstmt]
    | Texpr e when e.typ <> Tnoreturn && e.typ <> Tvoid -> raise (Typing_error "statement in a block isn't of type void or noreturn")
    | _ ->
      let env, l = typing_block_aux env can_break return_type l in
      env, tstmt::l
  end


and typing_expr env (e: expr) = 
  match e with
  | Econst n -> {desc = Tconst n; typ = Tint}
  | Evar s ->
    {desc = Tvar s;
     typ = match Strmap.find_opt s env with
           | None -> raise (Typing_error "tried to access a non-initialised variable")
           | Some (Fun _) -> raise (Typing_error "tried using a function without calling it")
           | Some (Var v) -> v.used <- true; v.typ }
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
          if      op = Eq  then {desc = Tvar (if Int64.compare i j =  0 then "true" else "false"); typ = Tbool}
          else if op = Neq then {desc = Tvar (if Int64.compare i j <> 0 then "true" else "false"); typ = Tbool}
          else if op = Lte then {desc = Tvar (if Int64.compare i j <= 0 then "true" else "false"); typ = Tbool}
          else if op = Lt  then {desc = Tvar (if Int64.compare i j <  0 then "true" else "false"); typ = Tbool}
          else if op = Gte then {desc = Tvar (if Int64.compare i j >= 0 then "true" else "false"); typ = Tbool}
          else                  {desc = Tvar (if Int64.compare i j >  0 then "true" else "false"); typ = Tbool}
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
          if      op = Add then {desc = Tconst (Int64.add i j); typ = Tint}
          else if op = Sub then {desc = Tconst (Int64.sub i j); typ = Tint}
          else                  {desc = Tconst (Int64.mul i j); typ = Tint}
        | _ -> 
          if     (e1.typ = Ti64 && e2.typ = Tint) ||
                 (e1.typ = Tint && e2.typ = Ti64) ||
                 (e1.typ = Ti64 && e2.typ = Ti64) then
            {desc = Tbinop (op, e1, e2); typ = Ti64}
          else if(e1.typ = Tu64 && e2.typ = Tint) then begin
            match e2.desc with
            | Tconst i when Int64.compare i 0L < 0 ->
              raise (Typing_error "tried applying a binary operator on an unsigned int value and a negative int literal")
            | _ ->
              {desc = Tbinop (op, e1, e2); typ = Tu64}
          end
          else if (e1.typ = Tint && e2.typ = Tu64) then begin
            match e1.desc with
            | Tconst i when Int64.compare i 0L < 0 ->
              raise (Typing_error "tried applying a binary operator on an unsigned int value and a negative int literal")
            | Tconst i when i = 0L && op = Sub ->
              raise (Typing_error "tried negating an unsigned int value")
            | _ ->
              {desc = Tbinop (op, e1, e2); typ = Tu64}
          end
          else if (e1.typ = Tu64 && e2.typ = Tu64) then
            {desc = Tbinop (op, e1, e2); typ = Tu64}
          else raise (Typing_error ("binary operator applied to incompatible types"))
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



and typing_stmt env can_break return_type (s:stmt)=
  match s with
  | Sexpr e -> (
    let e = typing_expr env e in
    if e.typ <> Tnoreturn && e.typ <> Tvoid then
      raise (Typing_error "statement isn't of type void or noreturn")
    else
      env, Texpr e )
  | Sreturn None ->
    if return_type = Tvoid then env, Treturn None
    else raise (Typing_error "empty return statement in a function whose return type is not void")
  | Sreturn (Some e) -> begin
    if return_type = Tnone then raise (Typing_error "return statement inside a defer block")
    else
      let e = typing_expr env e in begin
      match e.desc with
      | Tconst i when Int64.compare i 0L < 0 && return_type = Tu64 ->
        raise (Typing_error "tried to return a negative integer in a function whose return type is u64")
      | _ -> 
        if e.typ = Tnoreturn then
          raise (Typing_error "tried to return an expression of type noreturn")
        else if compatible return_type e.typ then env, Treturn (Some (e))
        else raise (Typing_error "returned expression does not match the function's return type")
    end
  end
  | Svar (name, typ, e) -> begin
    match Strmap.find_opt name env with
    | Some _ -> raise (Typing_error "tried to initialise a variable with an aleary assigned name")
    | None -> begin
      let e = typing_expr env e
      and typ = typ_of_str typ in
      if e.typ = Tnoreturn then
        raise (Typing_error "tried setting a variable to an expression with type noreturn");
      match e.desc with
      | Tconst i when Int64.compare i 0L < 0 && typ=Tu64 ->
        raise (Typing_error "tried to initalise an unsigned int to a negative value")
      | _ ->
        if compatible typ e.typ then
          (Strmap.add name (Var{typ=typ; mut=true; set=false; used=false}) env), Tvar (name, typ, e)
        else raise (Typing_error "tried to initialise a variable with an expression of incompatible type")
    end
  end
  | Sconst (name, typ, e) -> begin
    match Strmap.find_opt name env with
    | Some _ -> raise (Typing_error "tried to initialise a variable with an aleary assigned name")
    | None -> begin
      let e = typing_expr env e
      and typ = typ_of_str typ in
      if e.typ = Tnoreturn then
        raise (Typing_error "tried setting a variable to an expression with type noreturn");
      match e.desc with
      | Tconst i when Int64.compare i 0L < 0 && typ=Tu64 ->
        raise (Typing_error "tried to initalise an unsigned int to a negative value")
      | _ ->
        if compatible typ e.typ then
          (Strmap.add name (Var{typ=typ; mut=false; set=true; used=false}) env), Tconst (name, typ, e)
        else raise (Typing_error "tried to initialise a constant with an expression of incompatible type")
    end
  end
  | Sif (e, b, s) -> begin
    let e = typing_expr env e in
    match e.desc with
    | Tvar name when name = "true" ->
      env, Tblock (snd (typing_block env can_break return_type b))
    | Tvar name when name = "false" ->
      env, Tblock (snd (typing_block env can_break return_type b))
    | _ ->
      if e.typ <> Tbool then
        raise (Typing_error "the condition of the if statement is not a boolean")
      else
          env, Tif (e,
                    snd (typing_block env can_break return_type b),
                    snd (typing_block env can_break return_type s))
  end
  | Swhile (e, block) ->
    env, Twhile (typing_expr env e,
                 snd (typing_block env true return_type block))
  | Sbreak ->
    if can_break then env, Tbreak
    else raise (Typing_error "break statement not inside of a loop")
  | Scontinue ->
    if can_break then env, Tcontinue
    else raise (Typing_error "continue statement not inside of a loop")
  | Sdefer block ->
    env, Tdefer (snd (typing_block env false Tnone block))
  | Sblock block ->
    env, Tblock (snd (typing_block env can_break return_type block))
  | Sset (name, e) -> begin
    match Strmap.find_opt name env with
    | None when Char.code name.[0] < 48 || Char.code name.[0] > 57 -> raise (Typing_error "tried setting an undefined variable")
    | None -> env, Tset (name, typing_expr env e)
    | Some (Fun _) -> raise (Typing_error "tried setting a function like a variable")
    | Some (Var v) -> begin
      if v.mut then (
        v.set <- true;
        v.used <- true;
        let e = typing_expr env e in
        if e.typ = Tnoreturn then
          raise (Typing_error "tried setting a variable to an expression with type noreturn");
        match e.desc with
        | Tconst i when Int64.compare i 0L < 0 && v.typ = Tu64 ->
          raise (Typing_error "tried setting an unsigned int variable to a negative int litteral")
        | _ ->
          if compatible v.typ e.typ then env, Tset (name, e)
          else raise (Typing_error "tried setting a variable to an expression with incompatible type")
      ) else raise (Typing_error "tried modifying a constant")
    end
  end
  | Sprint (s, args) -> begin
    let args = (List.map (typing_expr env) args) in
    check_print_args s args;
    env, Tprint (s,args)
  end


