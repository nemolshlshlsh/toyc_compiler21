#include "ast/ast.hpp"
#include <iostream>
#include <iomanip>

// 打印缩进辅助函数：根据缩进级别输出相应数量的空格
void printIndent(int indent) {
    for (int i = 0; i < indent; ++i) {
        std::cout << "  ";
    }
}

// BinaryExpression - 二元表达式节点
// 接受访问者模式，允许访问者访问此节点
void BinaryExpression::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印二元表达式：显示操作符和左右操作数
void BinaryExpression::print(int indent) const {
    printIndent(indent);
    std::cout << "BinaryExpression: ";
    switch (op) {
        case ADD: std::cout << "+"; break;
        case SUB: std::cout << "-"; break;
        case MUL: std::cout << "*"; break;
        case DIV: std::cout << "/"; break;
        case MOD: std::cout << "%"; break;
        case LT: std::cout << "<"; break;
        case LE: std::cout << "<="; break;
        case GT: std::cout << ">"; break;
        case GE: std::cout << ">="; break;
        case EQ: std::cout << "=="; break;
        case NE: std::cout << "!="; break;
        case AND: std::cout << "&&"; break;
        case OR: std::cout << "||"; break;
    }
    std::cout << std::endl;
    left->print(indent + 1);
    right->print(indent + 1);
}

// UnaryExpression - 一元表达式节点
// 接受访问者模式，允许访问者访问此节点
void UnaryExpression::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印一元表达式：显示操作符和操作数
void UnaryExpression::print(int indent) const {
    printIndent(indent);
    std::cout << "UnaryExpression: ";
    switch (op) {
        case PLUS: std::cout << "+"; break;
        case MINUS: std::cout << "-"; break;
        case NOT: std::cout << "!"; break;
    }
    std::cout << std::endl;
    operand->print(indent + 1);
}

// NumberLiteral - 数字字面量节点
// 接受访问者模式，允许访问者访问此节点
void NumberLiteral::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印数字字面量：显示数值
void NumberLiteral::print(int indent) const {
    printIndent(indent);
    std::cout << "NumberLiteral: " << value << std::endl;
}

// Identifier - 标识符节点
// 接受访问者模式，允许访问者访问此节点
void Identifier::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印标识符：显示变量名或函数名
void Identifier::print(int indent) const {
    printIndent(indent);
    std::cout << "Identifier: " << name << std::endl;
}

// FunctionCall - 函数调用节点
// 接受访问者模式，允许访问者访问此节点
void FunctionCall::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印函数调用：显示函数名和所有参数
void FunctionCall::print(int indent) const {
    printIndent(indent);
    std::cout << "FunctionCall: " << functionName << std::endl;
    for (const auto& arg : arguments) {
        arg->print(indent + 1);
    }
}

// AssignmentStatement - 赋值语句节点
// 接受访问者模式，允许访问者访问此节点
void AssignmentStatement::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印赋值语句：显示变量名和赋值表达式
void AssignmentStatement::print(int indent) const {
    printIndent(indent);
    std::cout << "Assignment: " << variable << std::endl;
    value->print(indent + 1);
}

// VariableDeclaration - 变量声明节点
// 接受访问者模式，允许访问者访问此节点
void VariableDeclaration::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印变量声明：显示变量名和可选的初始化表达式
void VariableDeclaration::print(int indent) const {
    printIndent(indent);
    std::cout << "VariableDeclaration: " << name << std::endl;
    if (initializer) {
        initializer->print(indent + 1);
    }
}

// Block - 代码块节点
// 接受访问者模式，允许访问者访问此节点
void Block::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印代码块：显示块中的所有语句
void Block::print(int indent) const {
    printIndent(indent);
    std::cout << "Block:" << std::endl;
    for (const auto& stmt : statements) {
        stmt->print(indent + 1);
    }
}

// IfStatement - if条件语句节点
// 接受访问者模式，允许访问者访问此节点
void IfStatement::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印if语句：显示条件表达式、then分支和可选的else分支
void IfStatement::print(int indent) const {
    printIndent(indent);
    std::cout << "IfStatement:" << std::endl;
    printIndent(indent + 1);
    std::cout << "Condition:" << std::endl;
    condition->print(indent + 2);
    printIndent(indent + 1);
    std::cout << "Then:" << std::endl;
    thenStatement->print(indent + 2);
    if (elseStatement) {
        printIndent(indent + 1);
        std::cout << "Else:" << std::endl;
        elseStatement->print(indent + 2);
    }
}

// WhileStatement - while循环语句节点
// 接受访问者模式，允许访问者访问此节点
void WhileStatement::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印while语句：显示条件表达式和循环体
void WhileStatement::print(int indent) const {
    printIndent(indent);
    std::cout << "WhileStatement:" << std::endl;
    printIndent(indent + 1);
    std::cout << "Condition:" << std::endl;
    condition->print(indent + 2);
    printIndent(indent + 1);
    std::cout << "Body:" << std::endl;
    body->print(indent + 2);
}

// BreakStatement - break语句节点
// 接受访问者模式，允许访问者访问此节点
void BreakStatement::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印break语句
void BreakStatement::print(int indent) const {
    printIndent(indent);
    std::cout << "BreakStatement" << std::endl;
}

// ContinueStatement - continue语句节点
// 接受访问者模式，允许访问者访问此节点
void ContinueStatement::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印continue语句
void ContinueStatement::print(int indent) const {
    printIndent(indent);
    std::cout << "ContinueStatement" << std::endl;
}

// ReturnStatement - return语句节点
// 接受访问者模式，允许访问者访问此节点
void ReturnStatement::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印return语句：显示可选的返回值表达式
void ReturnStatement::print(int indent) const {
    printIndent(indent);
    std::cout << "ReturnStatement:" << std::endl;
    if (value) {
        value->print(indent + 1);
    }
}

// ExpressionStatement - 表达式语句节点
// 接受访问者模式，允许访问者访问此节点
void ExpressionStatement::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印表达式语句：显示表达式内容
void ExpressionStatement::print(int indent) const {
    printIndent(indent);
    std::cout << "ExpressionStatement:" << std::endl;
    expression->print(indent + 1);
}

// FunctionDefinition - 函数定义节点
// 接受访问者模式，允许访问者访问此节点
void FunctionDefinition::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印函数定义：显示函数名、返回类型、参数列表和函数体
void FunctionDefinition::print(int indent) const {
    printIndent(indent);
    std::cout << "FunctionDefinition: " << name;
    std::cout << " (" << (returnType == Expression::INT ? "int" : "void") << ")" << std::endl;
    for (const auto& param : parameters) {
        printIndent(indent + 1);
        std::cout << "Parameter: " << param.name << " (int)" << std::endl;
    }
    body->print(indent + 1);
}

// CompilationUnit - 编译单元节点（根节点）
// 接受访问者模式，允许访问者访问此节点
void CompilationUnit::accept(Visitor& visitor) {
    visitor.visit(*this);
}

// 打印编译单元：显示所有函数定义
void CompilationUnit::print(int indent) const {
    printIndent(indent);
    std::cout << "CompilationUnit:" << std::endl;
    for (const auto& func : functions) {
        func->print(indent + 1);
    }
}