open Ir
open Ast

(* 环境映射：变量名到临时变量的映射表 *)
type variable_env = (string, temp) Hashtbl.t

(* 为标签添加函数名前缀的辅助函数 *)
let create_function_label (builder: builder) (suffix: string) : label =
  new_label builder (builder.func_name ^ "_" ^ suffix)

(* 表达式代码生成器 *)
let rec generate_expression (builder: builder) (var_env: variable_env) (expression: expr): operand =
  match expression with
  | EInt value -> Const value
  | EId var_name ->
    let temp_var = Hashtbl.find var_env var_name in
    Temp temp_var
  | EUnOp (operator, operand_expr) ->
    let operand_result = generate_expression builder var_env operand_expr in
    let result_temp = new_temp builder in
    emit builder (UnOp (result_temp, operator, operand_result));
    Temp result_temp

  | EBinOp (And, left_expr, right_expr) ->
      (* 实现短路求值：如果左操作数为假，直接返回假 *)
      let result_temp = new_temp builder in
      let false_label = create_function_label builder "and_false" in
      let end_label = create_function_label builder "and_end" in

      let left_value = generate_expression builder var_env left_expr in
      emit builder (IfZero (left_value, false_label));
      let right_value = generate_expression builder var_env right_expr in
      emit builder (Move (result_temp, right_value));
      emit builder (Goto end_label);

      start_block builder false_label;
      emit builder (Move (result_temp, Const 0));
      emit builder (Goto end_label);

      start_block builder end_label;
      Temp result_temp

  | EBinOp (Or, left_expr, right_expr) ->
      (* 实现短路求值：如果左操作数为真，直接返回真 *)
      let result_temp = new_temp builder in
      let true_label = create_function_label builder "or_true" in
      let end_label = create_function_label builder "or_end" in

      let left_value = generate_expression builder var_env left_expr in
      emit builder (IfNotZero (left_value, true_label));
      let right_value = generate_expression builder var_env right_expr in
      emit builder (IfNotZero (right_value, true_label));
      emit builder (Move (result_temp, Const 0));
      emit builder (Goto end_label);
      
      start_block builder true_label;
      emit builder (Move (result_temp, Const 1));
      emit builder (Goto end_label);
      start_block builder end_label;
      Temp result_temp

  | EBinOp (operator, left_expr, right_expr) ->
    let left_operand = generate_expression builder var_env left_expr in
    let right_operand = generate_expression builder var_env right_expr in
    let result_temp = new_temp builder in
    emit builder (BinOp (result_temp, operator, left_operand, right_operand));
    Temp result_temp
    
  | ECall (function_name, argument_list) ->
    let argument_operands = List.map (generate_expression builder var_env) argument_list in
    let return_temp = new_temp builder in
    emit builder (Call (Some return_temp, function_name, argument_operands));
    Temp return_temp

(* 语句代码生成器 *)
let rec generate_statement (builder: builder) (var_env: variable_env) (statement: stmt): unit =
  match statement with
  | SExpr expr -> ignore (generate_expression builder var_env expr)
  
  | SDecl (var_name, init_expr) ->
    let new_temp_var = new_temp builder in
    Hashtbl.add var_env var_name new_temp_var;
    let init_value = generate_expression builder var_env init_expr in
    emit builder (Move (new_temp_var, init_value))
    
  | SAssign (var_name, value_expr) ->
    let target_temp = Hashtbl.find var_env var_name in
    let value_operand = generate_expression builder var_env value_expr in
    emit builder (Move (target_temp, value_operand))
    
  | SReturn None ->
    emit builder (Return None)
    
  | SReturn (Some return_expr) ->
    let return_value = generate_expression builder var_env return_expr in
    emit builder (Return (Some return_value))
    
  | SBlock statement_list ->
    (* 保存当前环境状态 *)
    let saved_env = Hashtbl.copy var_env in
    List.iter (generate_statement builder var_env) statement_list;
    (* 恢复环境状态 *)
    Hashtbl.clear var_env;
    Hashtbl.iter (fun key value -> Hashtbl.add var_env key value) saved_env
    
  | SIf (condition_expr, then_statement, else_statement_opt) ->
    let then_label = create_function_label builder "if_then" in
    let else_label = create_function_label builder "if_else" in
    let end_label = create_function_label builder "if_end" in

    let condition_value = generate_expression builder var_env condition_expr in
    emit builder (IfZero (condition_value, else_label));
    emit builder (Goto then_label);
    
    start_block builder then_label;
    generate_statement builder var_env then_statement;
    emit builder (Goto end_label);
    
    start_block builder else_label;
    (match else_statement_opt with
       | Some else_stmt -> generate_statement builder var_env else_stmt
       | None -> ());
    emit builder (Goto end_label);
    
    start_block builder end_label
    
  | SWhile (condition_expr, loop_body) ->
    let condition_label = create_function_label builder "while_condition" in
    let body_label = create_function_label builder "while_body" in
    let exit_label = create_function_label builder "while_exit" in

    emit builder (Goto condition_label);
    start_block builder condition_label;
    let condition_value = generate_expression builder var_env condition_expr in
    emit builder (IfZero (condition_value, exit_label));
    emit builder (Goto body_label);
    
    start_block builder body_label;
    (* 压入break和continue的目标标签 *)
    builder.break_stack := exit_label :: !(builder.break_stack);
    builder.continue_stack := condition_label :: !(builder.continue_stack);
    generate_statement builder var_env loop_body;
    (* 弹出标签 *)
    builder.break_stack := List.tl !(builder.break_stack);
    builder.continue_stack := List.tl !(builder.continue_stack);
    emit builder (Goto condition_label);
    
    start_block builder exit_label

  | SBreak ->
      let break_target = List.hd !(builder.break_stack) in
      emit builder (Goto break_target)

  | SContinue ->
      let continue_target = List.hd !(builder.continue_stack) in
      emit builder (Goto continue_target)

(* 函数代码生成器 *)
let generate_function (function_def: func_def) : func =
  (* 初始化代码生成器 *)
  let entry_block = mk_block (function_def.name ^ "_entry") in
  let code_builder = {
    func_name = function_def.name;
    cur_block = entry_block;
    blocks = [];
    tcnt = 0;
    lcnt = 0;
    break_stack = ref [];
    continue_stack = ref [];
  } in

  (* 创建变量环境并为参数分配临时变量 *)
  let variable_environment = Hashtbl.create 64 in
  let parameter_names =
    List.map (function PInt param_name ->
      let param_temp = new_temp code_builder in
      Hashtbl.add variable_environment param_name param_temp;
      param_name
    ) function_def.params
  in

  (* 生成函数体代码 *)
  generate_statement code_builder variable_environment function_def.body;

  (* 检查是否需要添加默认返回语句 *)
  (match List.rev code_builder.cur_block.code with
  | Return _ :: _ | Goto _ :: _ -> ()
  | _ ->
      emit code_builder (Return (if function_def.return_type = TInt then Some (Const 0) else None)));
  
  (* 完成基本块收集 *)
  code_builder.blocks <- code_builder.cur_block :: code_builder.blocks;
  let all_blocks = List.rev code_builder.blocks in

  (* 构建控制流图的边 *)
  let block_table = Hashtbl.create (List.length all_blocks) in
  List.iter (fun block -> Hashtbl.add block_table block.lbl block) all_blocks;
  
  let connect_blocks from_label to_label =
    let from_block = Hashtbl.find block_table from_label
    and to_block = Hashtbl.find block_table to_label in
    from_block.succ <- to_label :: from_block.succ;
    to_block.pred <- from_label :: to_block.pred
  in
  
  (* 判断指令是否为终结指令 *)
  let is_terminating_instruction = function
    | Goto _ | IfZero _ | IfNotZero _ | Return _ -> true
    | _ -> false
  in

  let extract_terminating_instructions code = 
    let rec collect_terms accumulator = function
      | [] -> accumulator
      | instruction :: rest when is_terminating_instruction instruction -> 
          collect_terms (instruction :: accumulator) rest
      | _ :: rest -> collect_terms accumulator rest
    in collect_terms [] (List.rev code)
  in
  
  List.iter (fun block ->
    let terminating_instructions = extract_terminating_instructions block.code in
    List.iter (function
      | Goto target_label -> connect_blocks block.lbl target_label
      | IfZero (_, target_label) -> connect_blocks block.lbl target_label
      | IfNotZero (_, target_label) -> connect_blocks block.lbl target_label
      | Return _ -> ()
      | _ -> ()
    ) terminating_instructions
  ) all_blocks;

  { name = function_def.name; params = parameter_names; blocks = all_blocks }

(* 编译单元代码生成器 *)
let compile_unit (CUnit function_list) : program =
  List.map generate_function function_list

(* 保持向后兼容的函数名 *)
let lower = compile_unit



