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
%token LPAR RPAR BEGIN END 
%token SEMI COMMA DOT
%token PRINT

%token VAR INT_TYPE BOOL_TYPE VOID_TYPE

%token CLASS NEW THIS ATTRIBUTE EXTENDS 

%token METHOD RETURN

%token EOF

%left OR
%left AND
%nonassoc EQ NEQ
%nonassoc LT LE GT GE
%left PLUS MINUS
%left STAR DIV MOD
%nonassoc UNARY
%left DOT

%start program
%type <Kawa.program> program

%%

program:
| globals=list(var_decl) classes=list(class_decl) MAIN BEGIN main=list(instruction) END EOF
    { { classes = classes; globals; main } }
;

var_decl:
| VAR ty=typ name=IDENT SEMI { (name, ty) }
;

class_decl:
| CLASS name=IDENT BEGIN attrs=list(attr_decl) methods=list(method_def) END { {
        class_name = name;
        attributes = attrs;
        methods = methods;
        parent = None
    } }
| CLASS name=IDENT EXTENDS parent=IDENT BEGIN attrs=list(attr_decl) methods=list(method_def) END { {
        class_name = name;
        attributes = attrs;
        methods = methods;
        parent = Some parent
    } }
;

attr_decl:
| ATTRIBUTE ty=typ name=IDENT SEMI { (name, ty) }
;

method_def:
| METHOD return_type=typ name=IDENT LPAR params=separated_list(COMMA, param_decl) RPAR BEGIN
    locals=list(var_decl) 
    code=list(instruction) 
    END { {
        method_name = name;  
        code = code; 
        params = params; 
        locals = locals; 
        return = return_type 
    } }
;

param_decl:
| ty=typ name=IDENT { (name, ty) } 
;

typ:
| INT_TYPE   { TInt }
| BOOL_TYPE  { TBool }
| name=IDENT { TClass name }
| VOID_TYPE  { TVoid }
;

instruction:
| PRINT LPAR e=expression RPAR SEMI { Print(e) }
| m=mem_access ASSIGN e=expression SEMI { Set(m, e) }
| IF LPAR e=expression RPAR BEGIN s1=list(instruction) END ELSE BEGIN s2=list(instruction) END 
    { If(e, s1, s2) } 
| WHILE LPAR e=expression RPAR BEGIN s=list(instruction) END { While(e, s) }
| RETURN e=expression SEMI { Return e }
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
| m=mem_access { Get m }
| MINUS e=expression %prec UNARY { Unop (Opp, e) }
| NOT e=expression %prec UNARY { Unop (Not, e) }
| e1=expression op=binop e2=expression { Binop(op, e1, e2) }
| LPAR e=expression RPAR { e }
| NEW class_name=IDENT { New class_name }
| THIS { This }
| receiver=expression DOT method_name=IDENT LPAR args=separated_list(COMMA, expression) RPAR
    { MethCall (receiver, method_name, args) }
;


mem_access:
| name=IDENT { Var name }
| e=expression DOT name=IDENT { Field (e, name) }
;