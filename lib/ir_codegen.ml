open Ir 
open Ast

let tab_indent = "\t"

(* 计算函数中使用的最大临时变量编号 *)
let calculate_max_temp (function_def: func) =
  List.fold_left (fun accumulator block ->
    List.fold_left (fun accumulator instruction ->
      let update_max_temp acc = function
        | Temp temp_id -> max acc temp_id
        | _ -> acc
      in
      match instruction with
      | Move(destination, operand) ->
          let acc = update_max_temp accumulator (Temp destination) in
          update_max_temp acc operand

      | UnOp(destination, _, operand) ->
          let acc = update_max_temp accumulator (Temp destination) in
          update_max_temp acc operand

      | BinOp(destination, _, operand1, operand2) ->
          let acc = update_max_temp accumulator (Temp destination) in
          let acc = update_max_temp acc operand1 in
          update_max_temp acc operand2

      | Call (Some destination, _, arguments) ->
          let acc = update_max_temp accumulator (Temp destination) in
          List.fold_left update_max_temp acc arguments

      | Call (None, _, arguments) ->
          List.fold_left update_max_temp accumulator arguments

      | IfZero (operand, _) ->
          update_max_temp accumulator operand

      | IfNotZero (operand, _) ->
          update_max_temp accumulator operand

      | Return (Some operand) ->
          update_max_temp accumulator operand

      | _ ->
          accumulator
    ) accumulator block.code
  ) (-1) function_def.blocks

(* 向缓冲区写入字符串并添加换行符 *)
let write_line buffer content =
  Buffer.add_string buffer content;
  Buffer.add_char buffer '\n'

(* 生成加载操作数的汇编代码 *)
let generate_operand_load buffer target_register = function
  | Const value ->
      write_line buffer (Printf.sprintf "li %s,%d" target_register value)
  | Temp temp_id ->
      let stack_offset = -(temp_id+1)*4 in
      write_line buffer (Printf.sprintf "lw %s,%d(s0)" target_register stack_offset)
  | Var variable_name ->
      failwith ("全局变量暂不支持: " ^ variable_name)

(* 生成单条指令的汇编代码 *)
let generate_instruction ~epilogue_label buffer = function
  | Move(destination, operand) ->
      generate_operand_load buffer "t0" operand;
      let destination_offset = -(destination+1)*4 in
      write_line buffer (Printf.sprintf "sw t0,%d(s0)" destination_offset)

  | UnOp(destination, Neg, argument) ->
      generate_operand_load buffer "t0" argument;
      write_line buffer "sub t0,x0,t0";
      let destination_offset = -(destination+1)*4 in
      write_line buffer (Printf.sprintf "sw t0,%d(s0)" destination_offset)
      
  | UnOp(destination, Not, argument) ->
      generate_operand_load buffer "t0" argument;
      write_line buffer "seqz t0,t0";
      let destination_offset = -(destination+1)*4 in
      write_line buffer (Printf.sprintf "sw t0,%d(s0)" destination_offset)

  | BinOp(destination, operator, arg1, arg2) ->
      generate_operand_load buffer "t0" arg1;
      generate_operand_load buffer "t1" arg2;
      (match operator with
       | Add -> write_line buffer "add t0,t0,t1"
       | Sub -> write_line buffer "sub t0,t0,t1"
       | Mul -> write_line buffer "mul t0,t0,t1"
       | Div -> write_line buffer "div t0,t0,t1"
       | Mod -> write_line buffer "rem t0,t0,t1"
       | Eq  -> write_line buffer "xor t0,t0,t1"; write_line buffer "seqz t0,t0"
       | Neq -> write_line buffer "xor t0,t0,t1"; write_line buffer "snez t0,t0"
       | Lt  -> write_line buffer "slt t0,t0,t1"
       | Le  -> write_line buffer "slt t0,t1,t0"; write_line buffer "xori t0,t0,1"
       | Gt  -> write_line buffer "slt t0,t1,t0"
       | Ge  -> write_line buffer "slt t0,t0,t1"; write_line buffer "xori t0,t0,1"
       | _   -> failwith "短路逻辑运算应该已在IR生成阶段展开");
      let destination_offset = -(destination+1)*4 in
      write_line buffer (Printf.sprintf "sw t0,%d(s0)" destination_offset)

  | Goto label ->
      write_line buffer (Printf.sprintf "j %s" label)

  | IfZero (operand, label) ->
      generate_operand_load buffer "t0" operand;
      write_line buffer (Printf.sprintf "beq t0,x0,%s" label)

  | IfNotZero (operand, label) ->
      generate_operand_load buffer "t0" operand;
      write_line buffer (Printf.sprintf "bne t0,x0,%s" label)

  | Return None ->
      write_line buffer "li a0,0";
      write_line buffer (Printf.sprintf "j %s" epilogue_label)

  | Return (Some operand) ->
      generate_operand_load buffer "a0" operand;
      write_line buffer (Printf.sprintf "j %s" epilogue_label)

  | Call (destination, function_name, arguments) ->
    let _ = List.length arguments in
    List.iteri (fun index argument ->
      if index < 8 then
        generate_operand_load buffer (Printf.sprintf "a%d" index) argument
      else begin
        generate_operand_load buffer "t0" argument;
        write_line buffer (Printf.sprintf "sw t0,%d(sp)" (-(index+1)*4))
      end
    ) arguments;
    
    write_line buffer (Printf.sprintf "call %s" function_name);
    
    match destination with
    | Some dest ->
        let dest_offset = -(dest+1)*4 in
        write_line buffer (Printf.sprintf "sw a0,%d(s0)" dest_offset)
    | None -> ()

(* 生成函数参数处理的汇编代码 *)
let generate_parameter_setup buffer (function_def: func) =
  let parameter_list = function_def.params in
  let parameter_count = List.length parameter_list in
  for i = 0 to (min 8 parameter_count-1) do
    let target_offset = -(i+1)*4 in
    write_line buffer (Printf.sprintf "sw a%d,%d(s0)" i target_offset)
  done

(* 生成单个函数的完整汇编代码 *)
let generate_function_assembly (function_def: func) =
  let assembly_buffer = Buffer.create 4096 in
  let max_temp_id = calculate_max_temp function_def in
  (* 计算栈帧大小，确保16字节对齐 *)
  let frame_size_bytes = ((max_temp_id + 3) * 4 + 15) land (lnot 15) in
  let epilogue_label = function_def.name ^ "__epilogue" in
  
  write_line assembly_buffer (Printf.sprintf "%s:" function_def.name);
  
  (* 函数序言：设置栈帧 *)
  write_line assembly_buffer (Printf.sprintf "addi sp,sp,-%d" frame_size_bytes);
  write_line assembly_buffer "sw ra,0(sp)";
  write_line assembly_buffer "sw s0,4(sp)";
  write_line assembly_buffer (Printf.sprintf "addi s0,sp,%d" frame_size_bytes);
  
  (* 处理函数参数 *)
  generate_parameter_setup assembly_buffer function_def;
  
  (* 生成所有基本块的代码 *)
  List.iter (fun block ->
    write_line assembly_buffer (block.lbl ^ ":");
    List.iter (generate_instruction ~epilogue_label:epilogue_label assembly_buffer) block.code
  ) function_def.blocks;
  
  (* 函数结尾：清理栈帧 *)
  write_line assembly_buffer (Printf.sprintf "%s:" epilogue_label);
  write_line assembly_buffer "lw ra,0(sp)";
  write_line assembly_buffer "lw s0,4(sp)";
  write_line assembly_buffer (Printf.sprintf "addi sp,sp,%d" frame_size_bytes);
  write_line assembly_buffer "ret";

  Buffer.contents assembly_buffer

(* 生成完整程序的汇编代码 *)
let generate_program_assembly (program_def: program) =
  let program_buffer = Buffer.create 8192 in
  (* 汇编文件头部 *)
  write_line program_buffer ".text";
  write_line program_buffer ".globl main";
  (* 生成所有函数的汇编代码 *)
  List.iter (fun function_def ->
    write_line program_buffer "";
    Buffer.add_string program_buffer (generate_function_assembly function_def)
  ) program_def;
  Buffer.contents program_buffer

(* 保持向后兼容的函数名 *)
let emit_program = generate_program_assembly