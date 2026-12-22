open Kawa

type value =
  | VInt  of int
  | VBool of bool
  | VObj  of obj
  | Null
and obj = {
  cls:    string;
  fields: (string, value) Hashtbl.t;
}

exception Error of string
exception Return of value

let exec_prog (p: program): unit =
  let env = Hashtbl.create 16 in
  List.iter (fun (x, _) -> Hashtbl.add env x Null) p.globals;

  let classes = Hashtbl.create 16 in
  List.iter (fun class_def -> Hashtbl.add classes class_def.class_name class_def) p.classes;
  let find_class name =
    match Hashtbl.find_opt classes name with
    | Some class_def -> class_def
    | None -> raise (Error ("unknown class: " ^ name))
  in
  let class_hierarchy (class_name : string) : class_def list =
    let rec collect visited name =
      if List.mem name visited then
        raise (Error ("inheritance cycle involving " ^ name));
      let class_def = find_class name in
      match class_def.parent with
      | None -> [class_def]
      | Some parent -> class_def :: collect (name :: visited) parent
    in
    collect [] class_name
  in
  let allocate_object (class_name : string) : obj =
    let fields = Hashtbl.create 8 in
    List.iter
      (fun class_def ->
        List.iter (fun (name, _) -> Hashtbl.replace fields name Null) class_def.attributes)
      (List.rev (class_hierarchy class_name));
    { cls = class_name; fields }
  in

  let rec eval_call (method_name : string) (receiver : obj) (args : value list) : value =
    let find_method class_def =
      List.find_opt (fun m -> m.method_name = method_name) class_def.methods
    in
    let method_def =
      match List.find_map find_method (class_hierarchy receiver.cls) with
      | Some m -> m
      | None -> raise (Error ("unknown method: " ^ method_name))
    in

    if List.length method_def.params <> List.length args then
      raise (Error ("wrong number of arguments for " ^ method_name));

    let lenv = Hashtbl.create 8 in
    Hashtbl.add lenv "this" (VObj receiver);
    List.iter2
      (fun (name, _) value -> Hashtbl.add lenv name value)
      method_def.params args;
    List.iter
      (fun (name, _) -> Hashtbl.add lenv name Null)
      method_def.locals;

    try
      exec_seq method_def.code lenv;
      Null
    with Return value -> value

  and exec_seq (instructions : instr list) (lenv : (string, value) Hashtbl.t) : unit =
    let variable_env name =
      if Hashtbl.mem lenv name then lenv
      else if Hashtbl.mem env name then env
      else raise (Error ("unknown variable: " ^ name))
    in
    let rec eval (expression : expr) : value =
      match expression with
      | Int n -> VInt n
      | Bool b -> VBool b
      | Unop (Opp, operand) -> VInt (-(eval_int operand))
      | Unop (Not, operand) -> VBool (not (eval_bool operand))
      | Binop (op, left, right) -> eval_binop op left right
      | Get (Var name) ->
          Hashtbl.find (variable_env name) name
      | New class_name ->
          VObj (allocate_object class_name)
      | NewCstr (class_name, args) ->
          let receiver = allocate_object class_name in
          let arg_values = List.map eval args in
          ignore (eval_call "constructor" receiver arg_values);
          VObj receiver
      | Get (Field (receiver, name)) ->
          let obj = eval_obj receiver in
          (match Hashtbl.find_opt obj.fields name with
           | Some value -> value
           | None -> raise (Error ("unknown field: " ^ name)))
      | This ->
          (match Hashtbl.find_opt lenv "this" with
           | Some receiver -> receiver
           | None -> raise (Error "this is only available inside a method"))
      | MethCall (receiver, name, args) ->
          let obj = eval_obj receiver in
          let arg_values = List.map eval args in
          eval_call name obj arg_values

    and eval_int expression =
      match eval expression with
      | VInt n -> n
      | _ -> assert false

    and eval_bool expression =
      match eval expression with
      | VBool b -> b
      | _ -> assert false

    and eval_obj expression =
      match eval expression with
      | VObj o -> o
      | Null -> raise (Error "expected an object, got null")
      | _ -> raise (Error "expected an object")

    and eval_binop op left right =
      let with_ints f =
        let a = eval_int left in
        let b = eval_int right in
        f a b
      in
      let equal () =
        let a = eval left in
        let b = eval right in
        match a, b with
        | VInt x, VInt y -> x = y
        | VBool x, VBool y -> x = y
        | VObj x, VObj y -> x == y
        | Null, Null -> true
        | _ -> false
      in
      match op with
      | Add -> VInt (with_ints (+))
      | Sub -> VInt (with_ints (-))
      | Mul -> VInt (with_ints ( * ))
      | Div -> VInt (with_ints (/))
      | Rem -> VInt (with_ints (mod))
      | Lt  -> VBool (with_ints (<))
      | Le  -> VBool (with_ints (<=))
      | Gt  -> VBool (with_ints (>))
      | Ge  -> VBool (with_ints (>=))
      | Eq  -> VBool (equal ())
      | Neq -> VBool (not (equal ()))
      | And -> VBool (eval_bool left && eval_bool right)
      | Or  -> VBool (eval_bool left || eval_bool right)
    in

    let rec exec (instruction : instr) : unit =
      match instruction with
      | Print e -> Printf.printf "%d\n" (eval_int e)
      | If (condition, then_branch, else_branch) ->
          if eval_bool condition then exec_block then_branch
          else exec_block else_branch
      | Set (Var name, rhs) ->
          let scope = variable_env name in
          Hashtbl.replace scope name (eval rhs)
      | Set (Field (receiver, name), rhs) ->
          let obj = eval_obj receiver in
          if Hashtbl.mem obj.fields name then
            Hashtbl.replace obj.fields name (eval rhs)
          else
            raise (Error ("unknown field: " ^ name))
      | While (condition, body) ->
          while eval_bool condition do
            exec_block body
          done
      | Kawa.Return e -> raise (Return (eval e))
      | Expr e -> ignore (eval e)
    and exec_block block =
      List.iter exec block
    in

    exec_block instructions
  in

  try exec_seq p.main (Hashtbl.create 1) with
  | Return _ -> raise (Error "return is only available inside a method")
