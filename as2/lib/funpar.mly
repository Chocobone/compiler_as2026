%{

module A = Absyn
module S = Symbol

let start_pos = Parsing.symbol_start
let end_pos = Parsing.symbol_end

(* position of the current rule *)
let pos () = (start_pos (), end_pos ())

(* wrap an expression with the position of the current rule *)
let mk e = A.Pos (pos (), e)

(* report a syntax error at the current position and abort *)
let parse_error (s : string) =
  Errormsg.error ((start_pos (), end_pos ()), s);
  raise Errormsg.Error

%}

%start prog

%token COMMA SEMICOLON COLON
%token LPAREN RPAREN
%token PLUS MINUS TIMES
%token LT EQ GT
%token AND NOT OR
%token WHILE DO REF BANG ASSIGN
%token IF THEN ELSE
%token LET IN FUN ARROW TYPE UMINUS
%token EOF
%token <string> ID
%token <int> NUM PROJ

%type <Absyn.prog> prog
%type <Absyn.exp> exp

/* precedence: lowest first */
%nonassoc IN                    /* let body extends as far as possible */
%right SEMICOLON
%nonassoc DO                    /* while e do e */
%nonassoc THEN                  /* if e then e */
%nonassoc ELSE                  /* if e then e else e */
%nonassoc ASSIGN
%left OR
%left AND
%nonassoc NOT
%nonassoc EQ LT GT
%left PLUS MINUS
%left TIMES
%left COLON
%right ARROW                    /* type arrow */
%right UMINUS BANG REF PROJ
%left LPAREN
%nonassoc TUPLE                 /* '>' closes a tuple rather than compare */

%%

prog :
    fundecs EOF                         { List.rev $1 }
;

fundecs :
    /* empty */                         { [] }
  | fundecs fundec                      { $2 :: $1 }
;

fundec :
    FUN ID LPAREN ID COLON tp RPAREN COLON tp EQ exp
      { (pos (), (S.symbol $2, S.symbol $4, $6, $9, $11)) }
;

tp :
    ID                                  { if $1 = "int" then A.Inttp
                                          else begin
                                            Errormsg.error (pos (), "unknown type: " ^ $1);
                                            raise Errormsg.Error
                                          end }
  | LT GT                               { A.Tupletp [] }
  | LT tps GT                           { A.Tupletp (List.rev $2) }
  | tp ARROW tp                         { A.Arrowtp ($1, $3) }
  | tp REF                              { A.Reftp $1 }
  | LPAREN tp RPAREN                    { $2 }
;

tps :
    tp                                  { [$1] }
  | tps COMMA tp                        { $3 :: $1 }
;

exp :
    LPAREN exp RPAREN                   { $2 }
  | ID                                  { mk (A.Id (S.symbol $1)) }
  | NUM                                 { mk (A.Int $1) }

  /* sequencing: evaluate e1, discard, evaluate e2 */
  | exp SEMICOLON exp                   { mk (A.Let (S.symbol "_", $1, $3)) }

  /* unary operators */
  | MINUS exp %prec UMINUS              { mk (A.Op (A.Sub, [A.Int 0; $2])) }
  | NOT exp                             { mk (A.If ($2, A.Int 0, A.Int 1)) }
  | BANG exp                            { mk (A.Op (A.Get, [$2])) }
  | REF exp                             { mk (A.Op (A.Ref, [$2])) }
  | PROJ exp                            { mk (A.Proj ($1, $2)) }

  /* binary operators */
  | exp PLUS exp                        { mk (A.Op (A.Add, [$1; $3])) }
  | exp MINUS exp                       { mk (A.Op (A.Sub, [$1; $3])) }
  | exp TIMES exp                       { mk (A.Op (A.Mul, [$1; $3])) }
  | exp EQ exp                          { mk (A.Op (A.Eq, [$1; $3])) }
  | exp LT exp                          { mk (A.Op (A.LT, [$1; $3])) }
  | exp GT exp                          { mk (A.Op (A.LT, [$3; $1])) }
  | exp AND exp                         { mk (A.If ($1, A.If ($3, A.Int 1, A.Int 0), A.Int 0)) }
  | exp OR exp                          { mk (A.If ($1, A.Int 1, A.If ($3, A.Int 1, A.Int 0))) }
  | exp ASSIGN exp                      { mk (A.Op (A.Set, [$1; $3])) }

  /* tuples */
  | LT GT                               { mk (A.Tuple []) }
  | LT exps GT                          { mk (A.Tuple (List.rev $2)) }

  /* function call */
  | exp LPAREN exp RPAREN               { mk (A.Call ($1, $3)) }

  /* type constraint */
  | exp COLON tp                        { mk (A.Constrain ($1, $3)) }

  /* control flow */
  | IF exp THEN exp ELSE exp            { mk (A.If ($2, $4, $6)) }
  | IF exp THEN exp                     { mk (A.If ($2, $4, A.Tuple [])) }
  | WHILE exp DO exp                    { mk (A.While ($2, $4)) }
  | LET ID EQ exp IN exp                { mk (A.Let (S.symbol $2, $4, $6)) }
;

/* tuple elements, in reverse order */
exps :
    exp %prec TUPLE                     { [$1] }
  | exps COMMA exp %prec TUPLE          { $3 :: $1 }
;

%%
