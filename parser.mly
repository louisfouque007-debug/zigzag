
/* Analyseur syntaxique */

%{
  open Ast

  let next_unnamed = ref 0
%}

/* Déclaration des tokens */
%token EOF
%token IF ELSE WHILE BREAK CONTINUE DEFER
%token CONST VAR FN PUB RETURN UNREACHABLE
%token <Int64.t> INT
%token <string> STRING
%token <string> IDENT
%token <string> BUILTIN
%token PLUS MINUS TIMES EQUALS IS_EQUAL IS_NEQUAL LESS LESS_EQ GREATER GREATER_EQ AND OR
%token LPAR RPAR LBRACK RBRACK DOT COMMA COLON SEMICOLON EXCLAMATION UNDERSCORE

/* Priorités et associativités des tokens */
%left OR
%left AND
%nonassoc IS_EQUAL IS_NEQUAL LESS LESS_EQ GREATER GREATER_EQ
%left PLUS MINUS
%left TIMES
%nonassoc unary_minus EXCLAMATION


%start file
%type <Ast.file> file

%%

file:
  s=std; d = list(fundef) EOF
    {{std=s; defs=d}}

std:
  CONST; id=IDENT; EQUALS; f=BUILTIN; LPAR; s=STRING; RPAR; SEMICOLON
  {{id=id; f=f; s=s}}

fundef:
  | p = boption(PUB); FN; name=IDENT; LPAR; params = separated_list(COMMA, param);
  RPAR; typ=typ; body=block
    {{name=name; params=params; body=body; typ=typ; public=p}}

param:
  | name=IDENT; COLON; typ=typ
  {{name=name; typ=typ}}
  | UNDERSCORE; COLON; typ=typ
  {{name=(incr next_unnamed; string_of_int !next_unnamed); typ=typ}}
 
typ:
  t=IDENT
    {t}

block:
  LBRACK; l=list(stmt); RBRACK
    {l}

stmt:
  | expr=expr; SEMICOLON
    { Sexpr (expr)}
  | RETURN; expr=expr?; SEMICOLON
    { Sreturn (expr) }
  | VAR; name=IDENT; COLON; typ=typ; EQUALS; expr=expr; SEMICOLON
    { Svar (name, typ, expr) }
  | CONST; name=IDENT; COLON; typ=typ; EQUALS; expr=expr; SEMICOLON
    { Sconst (name, typ, expr) }
  | IF; LPAR; cond=expr; RPAR; body=block; els=els?
    { Sif (cond, body, match els with | None -> [] | Some block -> block) }
  | WHILE; LPAR; cond=expr; RPAR; body=block
    { Swhile (cond, body) }
  | BREAK; SEMICOLON { Sbreak }
  | CONTINUE; SEMICOLON { Scontinue }
  | DEFER; stmt=simple_stmt { Sdefer (match stmt with | Sblock b -> b | _ -> [stmt])}
  | stmt=simple_stmt {stmt}

simple_stmt:
  | block=block
    { Sblock block }
  | name=IDENT; EQUALS; expr=expr; SEMICOLON
    { Sset (name, expr) }
  | UNDERSCORE; EQUALS; expr=expr; SEMICOLON
    { Sset ((incr next_unnamed; string_of_int !next_unnamed), expr) }
  | IDENT; DOT; IDENT; DOT; IDENT; LPAR; s=STRING; COMMA; DOT; LBRACK; l=separated_list(COMMA, expr); RBRACK; RPAR; SEMICOLON
    { Sprint (s, l) }

els:
  | ELSE; body=block
    { body }
  | ELSE; IF; LPAR; cond=expr; RPAR; body=block; els=els?
    { [Sif (cond, body, match els with | None -> [] | Some block -> block)] }


expr:
  | i=INT
    { Econst i }
  | name=IDENT
    { Evar name }
  | UNREACHABLE
    { Eunreachable }
  | EXCLAMATION; op=expr
    { Enot op }
  | MINUS; op=expr
    %prec unary_minus { Ebinop (Sub, Econst 0L, op) }
  | op1=expr; IS_EQUAL; op2=expr
    { Ebinop (Eq, op1, op2) }
  | op1=expr; IS_NEQUAL; op2=expr
    { Ebinop (Neq, op1, op2) }
  | op1=expr; LESS; op2=expr
    { Ebinop (Lt, op1, op2) }
  | op1=expr; LESS_EQ; op2=expr
    { Ebinop (Lte, op1, op2) }
  | op1=expr; GREATER; op2=expr
    { Ebinop (Gt, op1, op2) }
  | op1=expr; GREATER_EQ; op2=expr
    { Ebinop (Gte, op1, op2) }
  | op1=expr; PLUS; op2=expr
    { Ebinop (Add, op1, op2) }
  | op1=expr; MINUS; op2=expr
    { Ebinop (Sub, op1, op2) }
  | op1=expr; TIMES; op2=expr
    { Ebinop (Mul, op1, op2) }
  | op1=expr; AND; op2=expr
    { Ebinop (And, op1, op2) }
  | op1=expr; OR; op2=expr
    { Ebinop (Or, op1, op2) }
  | f=IDENT; LPAR; args=separated_list(COMMA, expr); RPAR
    { Ecall (f, args) }
  | f=BUILTIN; LPAR; args=separated_list(COMMA, expr); RPAR
    { Ecall (f, args) }
  | LPAR; expr=expr; RPAR
    { expr }
