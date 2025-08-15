open Ir 
open Ast

(* 辅助函数：计算两个值中的较大值 *)
let find_maximum a b = if a > b then a else b

(* 递归处理指令列表，计算最大临时变量编号 *)
let rec process_instruction_list instruction_list current_max =
  match instruction_list with
  | [] -> current_max
  | instruction :: remaining ->
      let new_max = 
        match instruction with
        | Move(dest, operand) ->
            let temp_max = find_maximum current_max dest in
            (match operand with
             | Temp t -> find_maximum temp_max t
             | _ -> temp_max)
        | UnOp(dest, _, operand) ->
            let temp_max = find_maximum current_max dest in
            (match operand with
             | Temp t -> find_maximum temp_max t
             | _ -> temp_max)
        | BinOp(dest, _, op1, op2) ->
            let temp_max = find_maximum current_max dest in
            let temp_max = 
              match op1 with
              | Temp t -> find_maximum temp_max t
              | _ -> temp_max in
            (match op2 with
             | Temp t -> find_maximum temp_max t
             | _ -> temp_max)
        | Call (Some dest, _, args) ->
            let temp_max = find_maximum current_max dest in
            List.fold_left (fun acc arg ->
              match arg with
              | Temp t -> find_maximum acc t
              | _ -> acc
            ) temp_max args
        | Call (None, _, args) ->
            List.fold_left (fun acc arg ->
              match arg with
              | Temp t -> find_maximum acc t
              | _ -> acc
            ) current_max args
        | IfZero (operand, _) | IfNotZero (operand, _) ->
            (match operand with
             | Temp t -> find_maximum current_max t
             | _ -> current_max)
        | Return (Some operand) ->
            (match operand with
             | Temp t -> find_maximum current_max t
             | _ -> current_max)
        | _ -> current_max
      in
      process_instruction_list remaining new_max

(* 递归处理基本块列表 *)
let rec process_block_list block_list current_max =
  match block_list with
  | [] -> current_max
  | block :: remaining ->
      let block_max = process_instruction_list block.code current_max in
      process_block_list remaining block_max

(* 计算函数中使用的最大临时变量编号 *)
let get_maximum_temp_id function_def =
  process_block_list function_def.blocks (-1)

(* 字符串缓冲区操作 *)
let append_string_with_newline buffer text =
  Buffer.add_string buffer text;
  Buffer.add_char buffer '\n'

(* 根据操作数类型生成不同的加载指令 *)
let create_operand_loading_code buffer register operand =
  match operand with
  | Const value ->
      append_string_with_newline buffer (Printf.sprintf "li %s,%d" register value)
  | Temp temp_id ->
      let offset = -(temp_id + 1) * 4 in
      append_string_with_newline buffer (Printf.sprintf "lw %s,%d(s0)" register offset)
  | Var var_name ->
      failwith ("不支持全局变量: " ^ var_name)

(* 生成算术运算指令 *)
let generate_arithmetic_operation buffer operator =
  match operator with
  | Add -> append_string_with_newline buffer "add t0,t0,t1"
  | Sub -> append_string_with_newline buffer "sub t0,t0,t1"
  | Mul -> append_string_with_newline buffer "mul t0,t0,t1"
  | Div -> append_string_with_newline buffer "div t0,t0,t1"
  | Mod -> append_string_with_newline buffer "rem t0,t0,t1"
  | _ -> failwith "不支持的算术运算符"

(* 生成比较运算指令 *)
let generate_comparison_operation buffer operator =
  match operator with
  | Eq -> 
      append_string_with_newline buffer "xor t0,t0,t1";
      append_string_with_newline buffer "seqz t0,t0"
  | Neq -> 
      append_string_with_newline buffer "xor t0,t0,t1";
      append_string_with_newline buffer "snez t0,t0"
  | Lt -> append_string_with_newline buffer "slt t0,t0,t1"
  | Le -> 
      append_string_with_newline buffer "slt t0,t1,t0";
      append_string_with_newline buffer "xori t0,t0,1"
  | Gt -> append_string_with_newline buffer "slt t0,t1,t0"
  | Ge -> 
      append_string_with_newline buffer "slt t0,t0,t1";
      append_string_with_newline buffer "xori t0,t0,1"
  | _ -> failwith "短路逻辑运算应在IR生成阶段处理"

(* 生成单条指令的汇编代码 *)
let translate_instruction buffer epilogue_label instruction =
  match instruction with
  | Move(dest, operand) ->
      create_operand_loading_code buffer "t0" operand;
      let dest_offset = -(dest + 1) * 4 in
      append_string_with_newline buffer (Printf.sprintf "sw t0,%d(s0)" dest_offset)

  | UnOp(dest, Neg, operand) ->
      create_operand_loading_code buffer "t0" operand;
      append_string_with_newline buffer "sub t0,x0,t0";
      let dest_offset = -(dest + 1) * 4 in
      append_string_with_newline buffer (Printf.sprintf "sw t0,%d(s0)" dest_offset)
      
  | UnOp(dest, Not, operand) ->
      create_operand_loading_code buffer "t0" operand;
      append_string_with_newline buffer "seqz t0,t0";
      let dest_offset = -(dest + 1) * 4 in
      append_string_with_newline buffer (Printf.sprintf "sw t0,%d(s0)" dest_offset)

  | BinOp(dest, operator, operand1, operand2) ->
      create_operand_loading_code buffer "t0" operand1;
      create_operand_loading_code buffer "t1" operand2;
      (match operator with
       | Add | Sub | Mul | Div | Mod -> generate_arithmetic_operation buffer operator
       | Eq | Neq | Lt | Le | Gt | Ge -> generate_comparison_operation buffer operator
       | _ -> failwith "不支持的二元运算符");
      let dest_offset = -(dest + 1) * 4 in
      append_string_with_newline buffer (Printf.sprintf "sw t0,%d(s0)" dest_offset)

  | Goto label ->
      append_string_with_newline buffer (Printf.sprintf "j %s" label)

  | IfZero (operand, label) ->
      create_operand_loading_code buffer "t0" operand;
      append_string_with_newline buffer (Printf.sprintf "beq t0,x0,%s" label)

  | IfNotZero (operand, label) ->
      create_operand_loading_code buffer "t0" operand;
      append_string_with_newline buffer (Printf.sprintf "bne t0,x0,%s" label)

  | Return None ->
      append_string_with_newline buffer "li a0,0";
      append_string_with_newline buffer (Printf.sprintf "j %s" epilogue_label)

  | Return (Some operand) ->
      create_operand_loading_code buffer "a0" operand;
      append_string_with_newline buffer (Printf.sprintf "j %s" epilogue_label)

  | Call (dest_opt, func_name, args) ->
      (* 处理函数参数 *)
      let process_argument index arg =
        if index < 8 then
          create_operand_loading_code buffer (Printf.sprintf "a%d" index) arg
        else begin
          create_operand_loading_code buffer "t0" arg;
          append_string_with_newline buffer (Printf.sprintf "sw t0,%d(sp)" (-(index + 1) * 4))
        end
      in
      List.iteri process_argument args;
      
      (* 调用函数 *)
      append_string_with_newline buffer (Printf.sprintf "call %s" func_name);
      
      (* 处理返回值 *)
      (match dest_opt with
       | Some dest ->
           let dest_offset = -(dest + 1) * 4 in
           append_string_with_newline buffer (Printf.sprintf "sw a0,%d(s0)" dest_offset)
       | None -> ())

(* 设置函数参数到栈帧 *)
let setup_function_parameters buffer function_def =
  let param_count = List.length function_def.params in
  let max_params = min 8 param_count in
  let rec setup_param index =
    if index < max_params then begin
      let target_offset = -(index + 1) * 4 in
      append_string_with_newline buffer (Printf.sprintf "sw a%d,%d(s0)" index target_offset);
      setup_param (index + 1)
    end
  in
  setup_param 0

(* 生成函数序言代码 *)
let generate_function_prologue buffer function_name frame_size =
  append_string_with_newline buffer (Printf.sprintf "%s:" function_name);
  append_string_with_newline buffer (Printf.sprintf "addi sp,sp,-%d" frame_size);
  append_string_with_newline buffer "sw ra,0(sp)";
  append_string_with_newline buffer "sw s0,4(sp)";
  append_string_with_newline buffer (Printf.sprintf "addi s0,sp,%d" frame_size)

(* 生成函数结尾代码 *)
let generate_function_epilogue buffer epilogue_label frame_size =
  append_string_with_newline buffer (Printf.sprintf "%s:" epilogue_label);
  append_string_with_newline buffer "lw ra,0(sp)";
  append_string_with_newline buffer "lw s0,4(sp)";
  append_string_with_newline buffer (Printf.sprintf "addi sp,sp,%d" frame_size);
  append_string_with_newline buffer "ret"

(* 处理基本块列表 *)
let process_blocks buffer epilogue_label blocks =
  let rec process_block_list block_list =
    match block_list with
    | [] -> ()
    | block :: remaining ->
        append_string_with_newline buffer (block.lbl ^ ":");
        List.iter (translate_instruction buffer epilogue_label) block.code;
        process_block_list remaining
  in
  process_block_list blocks

(* 生成单个函数的完整汇编代码 *)
let create_function_assembly function_def =
  let buffer = Buffer.create 4096 in
  let max_temp = get_maximum_temp_id function_def in
  let frame_size = ((max_temp + 3) * 4 + 15) land (lnot 15) in
  let epilogue_label = function_def.name ^ "__epilogue" in
  
  (* 生成函数序言 *)
  generate_function_prologue buffer function_def.name frame_size;
  
  (* 设置参数 *)
  setup_function_parameters buffer function_def;
  
  (* 生成基本块代码 *)
  process_blocks buffer epilogue_label function_def.blocks;
  
  (* 生成函数结尾 *)
  generate_function_epilogue buffer epilogue_label frame_size;

  Buffer.contents buffer

(* 生成程序头部 *)
let create_program_header buffer =
  append_string_with_newline buffer ".text";
  append_string_with_newline buffer ".globl main"

(* 处理函数列表 *)
let process_function_list buffer function_list =
  let rec process_functions functions =
    match functions with
    | [] -> ()
    | func :: remaining ->
        append_string_with_newline buffer "";
        Buffer.add_string buffer (create_function_assembly func);
        process_functions remaining
  in
  process_functions function_list

(* 生成完整程序的汇编代码 *)
let create_program_assembly program_def =
  let buffer = Buffer.create 8192 in
  
  (* 生成程序头部 *)
  create_program_header buffer;
  
  (* 生成所有函数的代码 *)
  process_function_list buffer program_def;
  
  Buffer.contents buffer