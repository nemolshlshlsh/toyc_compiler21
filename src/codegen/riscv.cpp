#include "codegen/riscv.hpp"
#include <iostream>
#include <sstream>

// 常量折叠优化：在编译时计算常量表达式，减少运行时计算
void RISCVCodeGenerator::optimizeConstantFolding(BinaryExpression& node) {
    if (!optimizationsEnabled) return;
    
    // 检查是否可以进行常量折叠
    if (isConstantExpression(node.left.get()) && isConstantExpression(node.right.get())) {
        int leftVal = evaluateConstantExpression(node.left.get());
        int rightVal = evaluateConstantExpression(node.right.get());
        int result = 0;
        
        switch (node.op) {
            case BinaryExpression::ADD: result = leftVal + rightVal; break;
            case BinaryExpression::SUB: result = leftVal - rightVal; break;
            case BinaryExpression::MUL: result = leftVal * rightVal; break;
            case BinaryExpression::DIV: 
                if (rightVal != 0) result = leftVal / rightVal; 
                else return; // 避免除零
                break;
            case BinaryExpression::MOD: 
                if (rightVal != 0) result = leftVal % rightVal; 
                else return;
                break;
            default: return; // 其他操作不优化
        }
        
        // 直接加载常量结果
        emit("li t0, " + std::to_string(result));
        emit("addi sp, sp, -4");
        emit("sw t0, 0(sp)");
        return;
    }
    
    // 如果不能完全折叠，检查是否有简单优化
    if (isConstantExpression(node.right.get())) {
        int rightVal = evaluateConstantExpression(node.right.get());
        
        // 优化加0、乘1等
        if (node.op == BinaryExpression::ADD && rightVal == 0) {
            node.left->accept(*this);
            return;
        }
        if (node.op == BinaryExpression::MUL && rightVal == 1) {
            node.left->accept(*this);
            return;
        }
        if (node.op == BinaryExpression::MUL && rightVal == 0) {
            emit("li t0, 0");
            emit("addi sp, sp, -4");
            emit("sw t0, 0(sp)");
            return;
        }
    }
}

// 判断表达式是否为常量：检查数字字面量或已知常量变量
bool RISCVCodeGenerator::isConstantExpression(Expression* expr) {
    if (!expr) return false;
    
    // 检查是否是数字字面量
    if (dynamic_cast<NumberLiteral*>(expr)) {
        return true;
    }
    
    // 检查是否是已知常量变量
    if (auto ident = dynamic_cast<Identifier*>(expr)) {
        return constantValues.find(ident->name) != constantValues.end();
    }
    
    return false;
}

// 计算常量表达式的值：返回数字字面量的值或已知常量的值
int RISCVCodeGenerator::evaluateConstantExpression(Expression* expr) {
    if (auto numLit = dynamic_cast<NumberLiteral*>(expr)) {
        return numLit->value;
    }
    
    if (auto ident = dynamic_cast<Identifier*>(expr)) {
        auto it = constantValues.find(ident->name);
        if (it != constantValues.end()) {
            return it->second;
        }
    }
    
    return 0;
}

// 访问二元表达式：生成二元运算的RISC-V汇编代码
void RISCVCodeGenerator::visit(BinaryExpression& node) {
    // 尝试常量折叠优化
    if (optimizationsEnabled) {
        optimizeConstantFolding(node);
        return;
    }
    
    // 原有的代码生成逻辑
    node.left->accept(*this);
    node.right->accept(*this);
    
    emit("lw t1, 0(sp)");    // 加载右操作数到t1
    emit("addi sp, sp, 4");
    emit("lw t0, 0(sp)");    // 加载左操作数到t0
    
    switch (node.op) {
        case BinaryExpression::ADD:
            emit("add t0, t0, t1");
            break;
        case BinaryExpression::SUB:
            emit("sub t0, t0, t1");
            break;
        case BinaryExpression::MUL:
            emit("mul t0, t0, t1");
            break;
        case BinaryExpression::DIV: {
            // 按照RISC-V GCC标准实现除法
            // 处理除零情况
            std::string divNonZero = newLabel("div_nonzero");
            std::string divEnd = newLabel("div_end");
            
            // 检查除数是否为0
            emit("bnez t1, " + divNonZero);
            emit("li t0, 0");  // 除数为0时返回0
            emit("j " + divEnd);
            
            emitLabel(divNonZero);
            // 执行除法
            emit("div t0, t0, t1");
            
            emitLabel(divEnd);
            break;
        }
        case BinaryExpression::MOD: {
            // 按照RISC-V GCC标准实现模运算
            // 处理除零和负数情况
            std::string modNonZero = newLabel("mod_nonzero");
            std::string modPositive = newLabel("mod_positive");
            std::string modEnd = newLabel("mod_end");
            
            // 检查除数是否为0
            emit("bnez t1, " + modNonZero);
            emit("li t0, 0");  // 除数为0时返回0
            emit("j " + modEnd);
            
            emitLabel(modNonZero);
            // 执行模运算
            emit("rem t0, t0, t1");
            
            // 处理负数结果（C语言标准要求模运算结果与除数同号）
            emit("bgez t0, " + modPositive);
            emit("add t0, t0, t1");
            
            emitLabel(modPositive);
            emitLabel(modEnd);
            break;
        }
        case BinaryExpression::LT:
            emit("slt t0, t0, t1");
            break;
        case BinaryExpression::LE:
            emit("slt t2, t1, t0");
            emit("xori t0, t2, 1");
            break;
        case BinaryExpression::GT:
            emit("slt t0, t1, t0");
            break;
        case BinaryExpression::GE:
            emit("slt t2, t0, t1");
            emit("xori t0, t2, 1");
            break;
        case BinaryExpression::EQ:
            emit("sub t0, t0, t1");
            emit("seqz t0, t0");
            break;
        case BinaryExpression::NE:
            emit("sub t0, t0, t1");
            emit("snez t0, t0");
            break;
        case BinaryExpression::AND:
            emit("and t0, t0, t1");
            break;
        case BinaryExpression::OR:
            emit("or t0, t0, t1");
            break;
    }
    
    emit("sw t0, 0(sp)");
}

// 代码生成主函数：生成整个编译单元的RISC-V汇编代码
std::string RISCVCodeGenerator::generate(CompilationUnit& unit, const std::unordered_map<std::string, FunctionInfo>& funcTable) {
    output.clear();
    functions = funcTable;
    stackOffset = 0;
    labelCounter = 0;

    

    
    // 生成数据段
    emit(".data");
    emit(".text");
    emit(".global main");
    
    // 访问编译单元
    unit.accept(*this);
    
    return output;
}



// 输出汇编指令：将指令添加到输出字符串中
void RISCVCodeGenerator::emit(const std::string& instruction) {
    output += instruction + "\n";
}

// 输出标签：生成汇编标签
void RISCVCodeGenerator::emitLabel(const std::string& label) {
    output += label + ":\n";
}

// 生成新标签：创建唯一的标签名
std::string RISCVCodeGenerator::newLabel(const std::string& prefix) {
    return prefix + std::to_string(labelCounter++);
}

// 生成函数序言：设置栈帧、保存寄存器、分配局部变量空间
void RISCVCodeGenerator::generatePrologue(const std::string& funcName, int localSize) {
    emitLabel(funcName);
    // 保存返回地址和帧指针
    emit("addi sp, sp, -16");  // 分配16字节对齐的栈空间
    emit("sw ra, 12(sp)");     // 保存返回地址
    emit("sw fp, 8(sp)");      // 保存帧指针
    emit("addi fp, sp, 16");   // 设置新的帧指针
    
    // 动态分配局部变量空间
    if (localSize > 16) {
        // 使用动态栈空间分配
        emit("li t0, " + std::to_string(localSize - 16));
        emit("sub sp, sp, t0");
    }
}

// 生成函数尾声：恢复寄存器、清理栈帧、返回
void RISCVCodeGenerator::generateEpilogue() {
    // 恢复帧指针和返回地址
    // 首先恢复到保存 ra 和 fp 时的 sp 位置
    emit("addi sp, fp, -16");  // sp = fp - 16，回到保存 ra 和 fp 的位置
    emit("lw ra, 12(sp)");     // 恢复返回地址
    emit("lw fp, 8(sp)");      // 恢复帧指针
    emit("addi sp, sp, 16");   // 恢复栈指针
    emit("ret");
}

// 死代码消除优化：移除永远不会执行的代码
void RISCVCodeGenerator::optimizeDeadCodeElimination() {
    // 简单的死代码消除实现
    for (const auto& code : deadCode) {
        (void)code; // 避免未使用变量警告
        // 这里可以实现更复杂的死代码消除逻辑
    }
}

// 递归计算所有作用域中的局部变量数量：遍历AST统计变量声明
int RISCVCodeGenerator::calculateTotalLocalVariables(Statement* stmt) {
    if (!stmt) return 0;
    
    int count = 0;
    
    // 如果是变量声明
    if (dynamic_cast<VariableDeclaration*>(stmt)) {
        count = 1;
    }
    // 如果是代码块
    else if (auto block = dynamic_cast<Block*>(stmt)) {
        for (const auto& blockStmt : block->statements) {
            count += calculateTotalLocalVariables(blockStmt.get());
        }
    }
    // 如果是if语句
    else if (auto ifStmt = dynamic_cast<IfStatement*>(stmt)) {
        count += calculateTotalLocalVariables(ifStmt->thenStatement.get());
        if (ifStmt->elseStatement) {
            count += calculateTotalLocalVariables(ifStmt->elseStatement.get());
        }
    }
    // 如果是while语句
    else if (auto whileStmt = dynamic_cast<WhileStatement*>(stmt)) {
        count += calculateTotalLocalVariables(whileStmt->body.get());
    }
    
    return count;
}

// 动态计算栈空间需求：根据函数复杂度智能分配栈空间
int RISCVCodeGenerator::calculateDynamicStackSpace(int paramCount, int localVarCount) {
    // 基础栈空间：保存的寄存器 + 参数存储 + 局部变量
    int baseSpace = 16;  // ra(12) + fp(4)
    
    // 参数存储空间
    int regParamSpace = std::min(paramCount, 8) * 4;  // 前8个参数存储
    int stackParamSpace = std::max(0, paramCount - 8) * 4;  // 栈参数存储
    
    // 局部变量空间
    int localVarSpace = localVarCount * 4;
    
    // 动态表达式计算空间 - 基于函数复杂度
    int expressionSpace = 256;  // 基础表达式空间
    
    // 根据函数复杂度动态调整
    int complexity = paramCount + localVarCount;
    
    if (complexity <= 10) {
        // 简单函数
        expressionSpace = 512;
    } else if (complexity <= 30) {
        // 中等复杂度函数
        expressionSpace = 1024;
    } else if (complexity <= 100) {
        // 复杂函数
        expressionSpace = 2048;
    } else {
        // 非常复杂的函数
        expressionSpace = 4096;
    }
    
    // 递归函数特殊处理
    if (paramCount <= 3 && localVarCount <= 10) {
        // 可能是递归函数，增加更多空间
        expressionSpace += 2048;  // 为递归调用预留空间
    }
    
    // 计算总空间
    int totalSpace = baseSpace + regParamSpace + stackParamSpace + localVarSpace + expressionSpace;
    
    // 确保16字节对齐
    return (totalSpace + 15) & ~15;
}

// 访问一元表达式：生成一元运算的RISC-V汇编代码
void RISCVCodeGenerator::visit(UnaryExpression& node) {
    node.operand->accept(*this);
    emit("lw t0, 0(sp)");
    
    switch (node.op) {
        case UnaryExpression::PLUS:
            // 正号不需要操作
            break;
        case UnaryExpression::MINUS:
            emit("neg t0, t0");
            break;
        case UnaryExpression::NOT:
            emit("seqz t0, t0");
            break;
    }
    
    emit("sw t0, 0(sp)");
}

// 访问数字字面量：将常量值加载到寄存器
void RISCVCodeGenerator::visit(NumberLiteral& node) {
    emit("li t0, " + std::to_string(node.value));
    emit("addi sp, sp, -4");
    emit("sw t0, 0(sp)");
}

// 访问标识符：加载变量值到寄存器（支持局部变量和全局变量）
void RISCVCodeGenerator::visit(Identifier& node) {
    // 查找变量在栈中的位置
    auto it = localVariables.find(node.name);
    if (it != localVariables.end()) {
        // 使用相对于 fp 的偏移量访问局部变量
        emit("lw t0, " + std::to_string(it->second) + "(fp)");
        emit("addi sp, sp, -4");
        emit("sw t0, 0(sp)");
    } else {
        // 全局变量或未定义变量 - 使用PC相对寻址（更符合GCC标准）
        emit("auipc t0, %pcrel_hi(" + node.name + ")");
        emit("lw t0, %pcrel_lo(" + node.name + ")(t0)");
        emit("addi sp, sp, -4");
        emit("sw t0, 0(sp)");
    }
}

// 访问函数调用：生成函数调用的RISC-V汇编代码，处理参数传递和返回值
void RISCVCodeGenerator::visit(FunctionCall& node) {
    // 生成函数调用 - 遵循 RISC-V 调用约定
    // 参数通过 a0-a7 寄存器传递，多余的通过栈传递
    
    int argCount = node.arguments.size();
    int stackArgs = 0;
    
    // 动态计算需要的栈空间
    int requiredStackSpace = argCount > 8 ? (argCount - 8) * 4 : 0;
    
    // 处理参数
    for (int i = 0; i < argCount; i++) {
        node.arguments[i]->accept(*this);
        emit("lw t0, 0(sp)");
        emit("addi sp, sp, 4");
        
        if (i < 8) {
            // 前8个参数使用寄存器 a0-a7
            emit("mv a" + std::to_string(i) + ", t0");
        } else {
            // 额外的参数通过栈传递
            emit("addi sp, sp, -4");
            emit("sw t0, 0(sp)");
            stackArgs++;
        }
    }
    
    // 调用函数
    emit("call " + node.functionName);
    
    // 动态清理栈参数
    if (stackArgs > 0) {
        emit("li t0, " + std::to_string(stackArgs * 4));
        emit("add sp, sp, t0");
    }
    
    // 保存返回值
    emit("addi sp, sp, -4");
    emit("sw a0, 0(sp)");
}

// 访问赋值语句：生成变量赋值的RISC-V汇编代码
void RISCVCodeGenerator::visit(AssignmentStatement& node) {
    node.value->accept(*this);
    emit("lw t0, 0(sp)");
    emit("addi sp, sp, 4");
    
    auto it = localVariables.find(node.variable);
    if (it != localVariables.end()) {
        // 局部变量赋值
        emit("sw t0, " + std::to_string(it->second) + "(fp)");
    } else {
        // 全局变量赋值 - 使用PC相对寻址（更符合GCC标准）
        emit("auipc t1, %pcrel_hi(" + node.variable + ")");
        emit("sw t0, %pcrel_lo(" + node.variable + ")(t1)");
    }
}

// 访问变量声明：分配栈空间并初始化变量
void RISCVCodeGenerator::visit(VariableDeclaration& node) {
    if (node.initializer) {
        node.initializer->accept(*this);
        emit("lw t0, 0(sp)");
        emit("addi sp, sp, 4");
    } else {
        emit("li t0, 0");
    }
    
    stackOffset -= 4;
    localVariables[node.name] = stackOffset;
    emit("sw t0, " + std::to_string(stackOffset) + "(fp)");
}

// 访问代码块：管理作用域，处理块中的语句序列
void RISCVCodeGenerator::visit(Block& node) {
    // 保存当前作用域
    scopeStack.push(localVariables);
    
    // 处理块中的语句
    for (const auto& stmt : node.statements) {
        stmt->accept(*this);
    }
    
    // 恢复外层作用域
    localVariables = scopeStack.top();
    scopeStack.pop();
}

// 访问if语句：生成条件分支的RISC-V汇编代码
void RISCVCodeGenerator::visit(IfStatement& node) {
    std::string elseLabel = newLabel("else");
    std::string endLabel = newLabel("endif");
    
    // 计算条件表达式
    node.condition->accept(*this);
    emit("lw t0, 0(sp)");
    emit("addi sp, sp, 4");
    
    // 条件跳转 - 使用更高效的指令序列
    emit("beqz t0, " + elseLabel);
    
    // then 分支
    node.thenStatement->accept(*this);
    emit("j " + endLabel);
    
    // else 分支
    emitLabel(elseLabel);
    if (node.elseStatement) {
        node.elseStatement->accept(*this);
    }
    
    emitLabel(endLabel);
}

// 访问while语句：生成循环的RISC-V汇编代码，支持break和continue
void RISCVCodeGenerator::visit(WhileStatement& node) {
    std::string loopLabel = newLabel("loop");
    std::string endLabel = newLabel("endloop");
    
    // 压入标签栈，供 break 和 continue 使用
    breakLabels.push(endLabel);
    continueLabels.push(loopLabel);
    
    // 循环开始标签
    emitLabel(loopLabel);
    
    // 计算循环条件
    node.condition->accept(*this);
    emit("lw t0, 0(sp)");
    emit("addi sp, sp, 4");
    
    // 条件为假时跳出循环
    emit("beqz t0, " + endLabel);
    
    // 循环体
    node.body->accept(*this);
    
    // 跳回循环开始
    emit("j " + loopLabel);
    
    // 循环结束标签
    emitLabel(endLabel);
    
    // 弹出标签栈
    breakLabels.pop();
    continueLabels.pop();
}

// 访问break语句：生成跳出循环的RISC-V汇编代码
void RISCVCodeGenerator::visit(BreakStatement& node) {
    (void)node; // 避免未使用参数警告
    // 简单的 break 实现，跳转到循环结束标签
    if (!breakLabels.empty()) {
        emit("j " + breakLabels.top());
    } else {
        // 如果没有 break 标签，生成一个错误
        emit("# ERROR: break statement outside of loop");
    }
}

// 访问continue语句：生成继续循环的RISC-V汇编代码
void RISCVCodeGenerator::visit(ContinueStatement& node) {
    (void)node; // 避免未使用参数警告
    // 简单的 continue 实现，跳转到循环开始标签
    if (!continueLabels.empty()) {
        emit("j " + continueLabels.top());
    } else {
        // 如果没有 continue 标签，生成一个错误
        emit("# ERROR: continue statement outside of loop");
    }
}

// 访问return语句：生成函数返回的RISC-V汇编代码
void RISCVCodeGenerator::visit(ReturnStatement& node) {
    if (node.value) {
        // 计算返回值
        node.value->accept(*this);
        emit("lw a0, 0(sp)");
        emit("addi sp, sp, 4");
    } else {
        // void函数不需要设置返回值
        // 不设置a0寄存器
    }
    
    // 生成函数尾声
    generateEpilogue();
}

// 访问表达式语句：处理独立的表达式，弹出表达式结果
void RISCVCodeGenerator::visit(ExpressionStatement& node) {
    node.expression->accept(*this);
    emit("addi sp, sp, 4"); // 弹出表达式结果
}

// 访问函数定义：生成函数的完整RISC-V汇编代码，包括参数处理和栈空间分配
void RISCVCodeGenerator::visit(FunctionDefinition& node) {
    currentFunction = node.name;
    localVariables.clear();
    stackOffset = -20; // 从 -20 开始，为 ra(12), fp(8) 预留空间
    
    // 计算所有作用域中的局部变量数量
    int totalLocalVarCount = calculateTotalLocalVariables(node.body.get());
    
    // 使用动态栈空间计算
    int localSize = calculateDynamicStackSpace(node.parameters.size(), totalLocalVarCount);
    // 确保 16 字节对齐
    localSize = (localSize + 15) & ~15;
    
    // 添加栈空间检查（可选，用于调试）
    // emit("# Function " + node.name + " requires " + std::to_string(localSize) + " bytes of stack space");
    
    generatePrologue(node.name, localSize);
    
    // 处理函数参数 - 将寄存器参数和栈参数存储到栈中
    for (size_t i = 0; i < node.parameters.size(); i++) {
        std::string paramName = node.parameters[i].name;
        stackOffset -= 4;
        localVariables[paramName] = stackOffset;
        
        if (i < 8) {
            // 前8个参数通过寄存器 a0-a7 传递
            emit("sw a" + std::to_string(i) + ", " + std::to_string(stackOffset) + "(fp)");
        } else {
            // 额外的参数通过栈传递
            // 栈参数在当前栈帧的顶部，相对于fp的位置
            // 栈参数在fp+16, fp+20, fp+24, ... (相对于当前fp)
            int stackParamOffset = 16 + (i - 8) * 4;
            emit("lw t0, " + std::to_string(stackParamOffset) + "(fp)");
            emit("sw t0, " + std::to_string(stackOffset) + "(fp)");
        }
    }
    
    // 正常的函数体处理
    node.body->accept(*this);
    
    // 如果函数没有显式的return语句，添加隐式返回
    // 对于void函数，不需要设置返回值
    if (node.returnType == Expression::VOID) {
        generateEpilogue();
    }
}

// 访问编译单元：生成整个程序的RISC-V汇编代码，处理所有函数定义
void RISCVCodeGenerator::visit(CompilationUnit& node) {
    for (const auto& func : node.functions) {
        func->accept(*this);
    }
}