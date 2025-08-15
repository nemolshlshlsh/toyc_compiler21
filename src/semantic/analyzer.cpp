#include "semantic/analyzer.hpp"
#include <iostream>

// 语义分析主函数：对整个编译单元进行语义检查
bool SemanticAnalyzer::analyze(CompilationUnit& unit) {
    errors.clear();
    
    // 收集所有函数声明
    for (auto& func : unit.functions) {
        std::vector<Expression::Type> paramTypes;
        for (const auto& param : func->parameters) {
            paramTypes.push_back(param.type);
        }
        
        if (functions.find(func->name) != functions.end()) {
            addError("Function '" + func->name + "' is already declared");
            continue;
        }
        
        functions[func->name] = FunctionInfo(func->name, func->returnType, paramTypes, true);
    }
    
    // 检查main函数
    if (!checkMainFunction()) {
        addError("Missing main function with signature: int main()");
    }
    

    
    // 分析函数体
    unit.accept(*this);
    
    return errors.empty();
}

// 添加语义错误：将错误信息添加到错误列表中
void SemanticAnalyzer::addError(const std::string& message) {
    errors.push_back(message);
}

// 检查main函数：验证main函数是否存在且签名正确
bool SemanticAnalyzer::checkMainFunction() {
    auto it = functions.find("main");
    if (it == functions.end()) {
        return false;
    }
    
    const FunctionInfo& mainFunc = it->second;
    return mainFunc.returnType == Expression::INT && mainFunc.paramTypes.empty();
}



// 访问编译单元：遍历所有函数定义进行语义分析
void SemanticAnalyzer::visit(CompilationUnit& node) {
    for (auto& func : node.functions) {
        func->accept(*this);
    }
}

// 访问函数定义：检查函数参数、函数体和返回值类型
void SemanticAnalyzer::visit(FunctionDefinition& node) {
    currentFunction = node.name;
    hasReturn = false;
    
    scope.enterScope();
    scope.resetOffset();
    
    // 添加参数到符号表
    for (const auto& param : node.parameters) {
        if (!scope.declareVariable(param.name, param.type, true)) {
            addError("Parameter '" + param.name + "' is already declared");
        }
    }
    
    // 分析函数体
    node.body->accept(*this);
    
    // 检查返回值
    if (node.returnType == Expression::INT && !hasReturn) {
        addError("Function '" + node.name + "' must return a value");
    }
    
    scope.exitScope();
}

// 访问代码块：管理作用域，检查块中的语句
void SemanticAnalyzer::visit(Block& node) {
    scope.enterScope();
    for (auto& stmt : node.statements) {
        stmt->accept(*this);
    }
    scope.exitScope();
}

// 访问变量声明：检查变量重复声明和初始化表达式
void SemanticAnalyzer::visit(VariableDeclaration& node) {
    if (!scope.declareVariable(node.name, Expression::INT)) {
        addError("Variable '" + node.name + "' is already declared in this scope");
        return;
    }
    
    if (node.initializer) {
        node.initializer->accept(*this);
    }
}

// 访问赋值语句：检查变量是否已声明和赋值表达式的有效性
void SemanticAnalyzer::visit(AssignmentStatement& node) {
    Symbol* symbol = scope.lookupVariable(node.variable);
    if (!symbol) {
        addError("Undefined variable '" + node.variable + "'");
        return;
    }
    
    node.value->accept(*this);
}

// 访问标识符：检查变量是否已声明
void SemanticAnalyzer::visit(Identifier& node) {
    Symbol* symbol = scope.lookupVariable(node.name);
    if (!symbol) {
        addError("Undefined variable '" + node.name + "'");
    }
}

// 访问函数调用：检查函数是否存在、参数数量和类型匹配
void SemanticAnalyzer::visit(FunctionCall& node) {
    auto it = functions.find(node.functionName);
    if (it == functions.end()) {
        addError("Undefined function '" + node.functionName + "'");
        return;
    }
    
    const FunctionInfo& funcInfo = it->second;
    
    // 检查参数数量
    if (node.arguments.size() != funcInfo.paramTypes.size()) {
        addError("Function '" + node.functionName + "' expects " + 
                std::to_string(funcInfo.paramTypes.size()) + " arguments, got " + 
                std::to_string(node.arguments.size()));
        return;
    }
    
    // 检查参数
    for (auto& arg : node.arguments) {
        arg->accept(*this);
    }
    
    // 设置返回类型
    const_cast<FunctionCall&>(node).returnType = funcInfo.returnType;
}

// 访问二元表达式：递归检查左右操作数
void SemanticAnalyzer::visit(BinaryExpression& node) {
    node.left->accept(*this);
    node.right->accept(*this);
}

// 访问一元表达式：递归检查操作数
void SemanticAnalyzer::visit(UnaryExpression& node) {
    node.operand->accept(*this);
}

// 访问数字字面量：数字字面量总是有效的，无需检查
void SemanticAnalyzer::visit(NumberLiteral& node) {
    (void)node; // 避免未使用参数警告
    // 数字字面量总是有效的
}

// 访问if语句：检查条件表达式和分支语句
void SemanticAnalyzer::visit(IfStatement& node) {
    node.condition->accept(*this);
    node.thenStatement->accept(*this);
    if (node.elseStatement) {
        node.elseStatement->accept(*this);
    }
}

// 访问while语句：检查条件表达式和循环体，管理循环深度
void SemanticAnalyzer::visit(WhileStatement& node) {
    node.condition->accept(*this);
    loopDepth++;
    node.body->accept(*this);
    loopDepth--;
}

// 访问break语句：检查是否在循环内部
void SemanticAnalyzer::visit(BreakStatement& node) {
    (void)node; // 避免未使用参数警告
    if (loopDepth == 0) {
        addError("break statement not within a loop");
    }
}

// 访问continue语句：检查是否在循环内部
void SemanticAnalyzer::visit(ContinueStatement& node) {
    (void)node; // 避免未使用参数警告
    if (loopDepth == 0) {
        addError("continue statement not within a loop");
    }
}

// 访问return语句：检查返回值类型与函数声明是否匹配
void SemanticAnalyzer::visit(ReturnStatement& node) {
    hasReturn = true;
    
    auto it = functions.find(currentFunction);
    if (it != functions.end()) {
        const FunctionInfo& funcInfo = it->second;
        
        if (funcInfo.returnType == Expression::VOID && node.value) {
            addError("void function should not return a value");
        } else if (funcInfo.returnType == Expression::INT && !node.value) {
            addError("non-void function must return a value");
        }
    }
    
    if (node.value) {
        node.value->accept(*this);
    }
}

// 访问表达式语句：检查表达式的有效性
void SemanticAnalyzer::visit(ExpressionStatement& node) {
    node.expression->accept(*this);
}