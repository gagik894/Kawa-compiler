%{

  open Lexing
  open Kawa

%}

%token <int> INT
%token TRUE FALSE
%token <string> IDENT
%token PLUS MINUS
%token STAR DIV
%token MOD
%token LT LE GT GE
%token AND OR
%token EQ NEQ
%token NOT

%token IF ELSE
%token WHILE

%token ASSIGN
%token MAIN
%token LPAR RPAR BEGIN END SEMI DOT
%token PRINT

%token VAR INT_TYPE BOOL_TYPE VOID_TYPE
%token CLASS ATTR EXTENDS NEW THIS

%token METHOD RETURN
%token COMMA

%token EOF

%left OR
%left AND
%nonassoc EQ NEQ
%nonassoc LT LE GT GE
%left PLUS MINUS
%left STAR DIV MOD
%nonassoc UNARY
%nonassoc DOT

%start program
%type <Kawa.program> program

%%

program:
| globals=list(var_decl) classes=list(class_decl)
  MAIN BEGIN main=list(instruction) END EOF
    { { classes; globals; main } }
;

var_decl:
| VAR ty=typ name=IDENT SEMI { (name, ty) }
;

class_decl:
| CLASS name=IDENT parent=option(parent_decl)
  BEGIN attrs=list(attr_decl) methods=list(method_decl) END
    { { class_name = name; attributes = attrs; methods; parent } }
;

parent_decl:
| EXTENDS name=IDENT { name }
;

method_decl:
| METHOD ret_typ=typ name=IDENT LPAR params=separated_list(COMMA, param_decl) RPAR BEGIN
  locals=list(var_decl)
  code=list(instruction)
  END
  { { method_name = name; code = code; params = params; locals = locals; return = ret_typ } }

param_decl:
| ty=typ name=IDENT { (name, ty) }

attr_decl:
| ATTR ty=typ name=IDENT SEMI { (name, ty) }
;


typ:
| INT_TYPE   { TInt }
| BOOL_TYPE  { TBool }
| name=IDENT { TClass name }
| VOID_TYPE  { TVoid }
;

instruction:
| PRINT LPAR e=expression RPAR SEMI { Print(e) }
| target=mem_access ASSIGN e=expression SEMI { Set (target, e) }
| IF LPAR e=expression RPAR BEGIN s1=list(instruction) END ELSE BEGIN s2=list(instruction) END 
    { If(e, s1, s2) } 
| WHILE LPAR e=expression RPAR BEGIN s=list(instruction) END { While(e, s) }
| RETURN e=expression SEMI { Return(e) }
| e=expression SEMI { Expr e }
;

%inline binop:
| PLUS { Add }
| MINUS { Sub }
| STAR { Mul }
| DIV { Div }
| MOD { Rem }
| EQ { Eq }
| NEQ { Neq }
| LT { Lt }
| LE { Le }
| GT { Gt }
| GE { Ge }
| AND { And }
| OR { Or }
;

expression:
| n=INT { Int(n) }
| TRUE { Bool(true) }
| FALSE { Bool(false) }
| access=mem_access { Get access }
| NEW class_name=IDENT { New class_name }
| NEW class_name=IDENT LPAR args=separated_list(COMMA, expression) RPAR
    { NewCstr (class_name, args) }
| THIS { This }
| receiver=expression DOT name=IDENT LPAR args=separated_list(COMMA, expression) RPAR
    { MethCall (receiver, name, args) }
| MINUS e=expression %prec UNARY { Unop (Opp, e) }
| NOT e=expression %prec UNARY { Unop (Not, e) }
| e1=expression op=binop e2=expression { Binop(op, e1, e2) }
| LPAR e=expression RPAR { e }
;

mem_access:
| name=IDENT { Var name }
| receiver=expression DOT name=IDENT { Field (receiver, name) }
;
