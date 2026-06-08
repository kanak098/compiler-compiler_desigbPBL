import ply.lex as lex
import ply.yacc as yacc
from js_parser import JSLexerConfig, JSParserConfig

class CLexerConfig:
    tokens = (
        "INT",
        "LONG",
        "RETURN",
        "IF",
        "ELSE",
        "FOR",
        "PRINTF",
        "SCANF",
        "SIZEOF",
        "ID",
        "NUMBER",
        "PLUSPLUS",
        "EQUALS",
        "EQ",
        "NE",
        "GE",
        "GREATER",
        "LE",
        "LESS",
        "SEMI",
        "LBRACE",
        "RBRACE",
        "LBRACKET",
        "RBRACKET",
        "LPAREN",
        "RPAREN",
        "PLUS",
        "MINUS",
        "TIMES",
        "DIVIDE",
        "AMP",
        "INCLUDE",
        "STRING",
        "COMMA",
        "HEADER",
    )

    t_ID = r"[a-zA-Z_][a-zA-Z0-9_]*"
    t_NUMBER = r"\d+"
    t_PLUSPLUS = r"\+\+"
    t_EQ = r"=="
    t_NE = r"!="
    t_GE = r">="
    t_GREATER = r">"
    t_EQUALS = r"="
    t_LE = r"<="
    t_LESS = r"<"
    t_SEMI = r";"
    t_LPAREN = r"\("
    t_RPAREN = r"\)"
    t_PLUS = r"\+"
    t_MINUS = r"-"
    t_TIMES = r"\*"
    t_DIVIDE = r"/"
    t_AMP = r"&"
    t_LBRACKET = r"\["
    t_RBRACKET = r"\]"
    t_LBRACE = r"\{"
    t_RBRACE = r"\}"
    t_COMMA = r","
    t_ignore = " \t"

    def t_newline(self, t):
        r"\n+"
        t.lexer.lineno += len(t.value)

    def t_INCLUDE(self, t):
        r"\#include"
        return t

    def t_HEADER(self, t):
        r"<\w+\.\w+>"
        return t

    def t_STRING(self, t):
        r'"[^"]*"'
        t.value = t.value[1:-1]
        return t

    def t_INT(self, t):
        r"int"
        return t

    def t_LONG(self, t):
        r"long"
        return t

    def t_ELSE(self, t):
        r"else"
        return t

    def t_FOR(self, t):
        r"for"
        return t

    def t_RETURN(self, t):
        r"return"
        return t

    def t_IF(self, t):
        r"if"
        return t

    def t_SCANF(self, t):
        r"scanf"
        return t

    def t_SIZEOF(self, t):
        r"sizeof"
        return t

    def t_PRINTF(self, t):
        r"printf"
        return t

    def t_comment_single_line(self, t):
        r"//[^\n]*"
        pass

    def t_comment_multi_line(self, t):
        r"/\*[\s\S]*?\*/"
        t.lexer.lineno += t.value.count("\n")

    def t_error(self, t):
        raise Exception(f"Illegal character: {t.value[0]}")

    def build(self):
        return lex.lex(module=self)


class CParserConfig:
    def __init__(self):
        self.tokens = CLexerConfig.tokens
        self.precedence = (
            ("right", "EQUALS"),
            ("left", "LESS", "LE", "GREATER", "GE", "EQ", "NE"),
            ("left", "PLUSPLUS"),
            ("left", "PLUS", "MINUS"),
            ("left", "TIMES", "DIVIDE"),
            ("right", "UMINUS"),
        )

    def p_program(self, p):
        """program : directives elements"""
        p[0] = {"type": "Program", "directives": p[1], "body": p[2]}

    def p_directives(self, p):
        """directives : directive
                      | directives directive
                      | """
        if len(p) == 2:
            p[0] = [p[1]]
        elif len(p) == 3:
            p[0] = p[1] + [p[2]]
        else:
            p[0] = []

    def p_directive(self, p):
        """directive : INCLUDE HEADER"""
        p[0] = {"type": "Include", "value": f"{p[1]}{p[2]}"}

    def p_elements(self, p):
        """elements : element
                    | elements element
                    | """
        if len(p) == 2:
            p[0] = [p[1]]
        elif len(p) == 3:
            p[0] = p[1] + [p[2]]
        else:
            p[0] = []

    def p_element(self, p):
        """element : function
                  | statement"""
        p[0] = p[1]

    def p_function(self, p):
        """function : type_spec ID LPAREN params RPAREN LBRACE statements RBRACE"""
        p[0] = {"type": "Function", "name": p[2], "params": p[4], "body": p[7]}

    def p_type_spec(self, p):
        """type_spec : INT
                     | LONG
                     | LONG LONG"""
        if len(p) == 2:
            p[0] = p[1]
        else:
            p[0] = f"{p[1]} {p[2]}"

    def p_params(self, p):
        """params : param
                 | params COMMA param
                 | """
        if len(p) == 2:
            p[0] = [p[1]]
        elif len(p) == 4:
            p[0] = p[1] + [p[3]]
        else:
            p[0] = []

    def p_param(self, p):
        """param : type_spec ID
                 | type_spec TIMES ID"""
        if len(p) == 3:
            p[0] = p[2]
        else:
            p[0] = p[3]

    def p_statements(self, p):
        """statements : statement
                      | statements statement
                      | """
        if len(p) == 2:
            p[0] = [p[1]]
        elif len(p) == 3:
            p[0] = p[1] + [p[2]]
        else:
            p[0] = []

    def p_statement_declaration(self, p):
        """statement : type_spec ID EQUALS expression SEMI
                     | type_spec ID SEMI
                     | type_spec TIMES ID EQUALS expression SEMI
                     | type_spec TIMES ID SEMI"""
        if len(p) == 6:
            p[0] = {"type": "Declaration", "var": p[2], "value": p[4]}
        elif len(p) == 7:
            p[0] = {"type": "Declaration", "var": p[3], "value": p[5]}
        else:
            name = p[2] if len(p) == 4 else p[3]
            p[0] = {"type": "Declaration", "var": name, "value": {"type": "Number", "value": 0}}

    def p_statement_if(self, p):
        """statement : IF LPAREN expression RPAREN LBRACE statements RBRACE
                     | IF LPAREN expression RPAREN statement
                     | IF LPAREN expression RPAREN LBRACE statements RBRACE ELSE LBRACE statements RBRACE
                     | IF LPAREN expression RPAREN statement ELSE statement"""
        if len(p) == 8:
            p[0] = {"type": "If", "condition": p[3], "body": p[6]}
        elif len(p) == 6:
            p[0] = {"type": "If", "condition": p[3], "body": [p[5]]}
        elif len(p) == 12:
            p[0] = {"type": "If", "condition": p[3], "body": p[6], "else_body": p[10]}
        else:
            p[0] = {"type": "If", "condition": p[3], "body": [p[5]], "else_body": [p[7]]}

    def p_statement_printf(self, p):
        """statement : PRINTF LPAREN STRING COMMA expression RPAREN SEMI"""
        p[0] = {"type": "Print", "value": p[5]}

    def p_statement_scanf(self, p):
        """statement : SCANF LPAREN STRING COMMA expression RPAREN SEMI"""
        p[0] = {"type": "Scan", "value": p[5]}

    def p_statement_return(self, p):
        """statement : RETURN expression SEMI"""
        p[0] = {"type": "Return", "value": p[2]}

    def p_statement_expr(self, p):
        """statement : expression SEMI"""
        p[0] = {"type": "ExprStmt", "expr": p[1]}

    def p_statement_assign(self, p):
        """statement : lvalue EQUALS expression SEMI"""
        p[0] = {"type": "Assignment", "target": p[1], "value": p[3]}

    def p_lvalue(self, p):
        """lvalue : ID
                  | expression LBRACKET expression RBRACKET"""
        if len(p) == 2:
            p[0] = {"type": "Identifier", "name": p[1]}
        else:
            p[0] = {"type": "Index", "base": p[1], "index": p[3]}

    def p_statement_for(self, p):
        """statement : FOR LPAREN for_init SEMI expression SEMI for_update RPAREN LBRACE statements RBRACE"""
        p[0] = {
            "type": "For",
            "init": p[3],
            "condition": p[5],
            "update": p[7],
            "body": p[10],
        }

    def p_for_init(self, p):
        """for_init : type_spec ID EQUALS expression
                    | ID EQUALS expression
                    | expression
                    | """
        if len(p) == 5:
            p[0] = {"type": "Declaration", "var": p[2], "value": p[4]}
        elif len(p) == 4:
            p[0] = {"type": "Assignment", "target": {"type": "Identifier", "name": p[1]}, "value": p[3]}
        elif len(p) == 2:
            p[0] = {"type": "ExprStmt", "expr": p[1]}
        else:
            p[0] = None

    def p_for_update(self, p):
        """for_update : expression
                      | """
        p[0] = p[1] if len(p) == 2 else None

    def p_expression_binary(self, p):
        """expression : expression PLUS expression
                      | expression MINUS expression
                      | expression TIMES expression
                      | expression DIVIDE expression
                      | expression LESS expression
                      | expression LE expression
                      | expression GREATER expression
                      | expression GE expression
                      | expression EQ expression
                      | expression NE expression"""
        p[0] = {"type": "BinaryOp", "op": p[2], "left": p[1], "right": p[3]}

    def p_expression_unary(self, p):
        """expression : MINUS expression %prec UMINUS
                      | AMP expression
                      | TIMES expression"""
        p[0] = {"type": "UnaryOp", "op": p[1], "value": p[2]}

    def p_expression_postfix(self, p):
        """expression : expression PLUSPLUS
                      | expression LBRACKET expression RBRACKET"""
        if len(p) == 3:
            p[0] = {"type": "PostfixOp", "op": "++", "value": p[1]}
        else:
            p[0] = {"type": "Index", "base": p[1], "index": p[3]}

    def p_expression_cast(self, p):
        """expression : LPAREN type_spec RPAREN expression
                      | LPAREN type_spec TIMES RPAREN expression"""
        p[0] = {"type": "Cast", "value": p[len(p) - 1]}

    def p_expression_sizeof(self, p):
        """expression : SIZEOF LPAREN type_spec RPAREN"""
        p[0] = {"type": "SizeOf", "value": p[3]}

    def p_expression_group(self, p):
        """expression : LPAREN expression RPAREN"""
        p[0] = p[2]

    def p_expression_call(self, p):
        """expression : ID LPAREN arguments RPAREN"""
        p[0] = {"type": "Call", "name": p[1], "args": p[3]}

    def p_arguments(self, p):
        """arguments : expression
                    | arguments COMMA expression
                    | """
        if len(p) == 2:
            p[0] = [p[1]]
        elif len(p) == 4:
            p[0] = p[1] + [p[3]]
        else:
            p[0] = []

    def p_expression_number(self, p):
        """expression : NUMBER"""
        p[0] = {"type": "Number", "value": int(p[1])}

    def p_expression_identifier(self, p):
        """expression : ID"""
        p[0] = {"type": "Identifier", "name": p[1]}

    def p_expression_string(self, p):
        """expression : STRING"""
        p[0] = {"type": "String", "value": p[1]}

    def p_error(self, p):
        if p:
            raise Exception(f"Syntax error at '{p.value}' on line {p.lineno}")
        raise Exception("Syntax error: Unexpected end of input")


def emit_expr(expr):
    if expr["type"] == "Number":
        return str(expr["value"])
    if expr["type"] == "String":
        return f'"{expr["value"]}"'
    if expr["type"] == "Identifier":
        return expr["name"]
    if expr["type"] == "BinaryOp":
        return f"{emit_expr(expr['left'])} {expr['op']} {emit_expr(expr['right'])}"
    if expr["type"] == "UnaryOp":
        return f"{expr['op']}{emit_expr(expr['value'])}"
    if expr["type"] == "PostfixOp":
        return f"{emit_expr(expr['value'])}{expr['op']}"
    if expr["type"] == "Index":
        return f"{emit_expr(expr['base'])}[{emit_expr(expr['index'])}]"
    if expr["type"] == "Cast":
        return emit_expr(expr["value"])
    if expr["type"] == "SizeOf":
        return "1"
    if expr["type"] == "Call":
        args = ", ".join(emit_expr(arg) for arg in expr["args"])
        return f"{expr['name']}({args})"
    raise ValueError(f"Unsupported expression type: {expr['type']}")


def scan_target(expr):
    if expr.get("type") == "UnaryOp" and expr.get("op") == "&":
        return emit_expr(expr["value"])
    return emit_expr(expr)


def python_codegen(ast):
    code = []
    indent = 0

    def write(line):
        code.append(("    " * indent) + line)

    def gen_node(node):
        nonlocal indent
        t = node["type"]
        if t == "Function":
            params = ", ".join(node["params"])
            write(f"def {node['name']}({params}):")
            indent += 1
            if node["body"]:
                for stmt in node["body"]:
                    gen_node(stmt)
            else:
                write("pass")
            indent -= 1
            code.append("")
        elif t == "Declaration":
            write(f"{node['var']} = {emit_expr(node['value'])}")
        elif t == "If":
            write(f"if {emit_expr(node['condition'])}:")
            indent += 1
            for stmt in node["body"]:
                gen_node(stmt)
            indent -= 1
            if node.get("else_body"):
                write("else:")
                indent += 1
                for stmt in node["else_body"]:
                    gen_node(stmt)
                indent -= 1
        elif t == "Print":
            write(f"print({emit_expr(node['value'])})")
        elif t == "Scan":
            write(f"{scan_target(node['value'])} = int(input())")
        elif t == "Return":
            write(f"return {emit_expr(node['value'])}")
        elif t == "Assignment":
            write(f"{emit_expr(node['target'])} = {emit_expr(node['value'])}")
        elif t == "For":
            if node["init"] is not None:
                gen_node(node["init"])
            write(f"while {emit_expr(node['condition'])}:")
            indent += 1
            for stmt in node["body"]:
                gen_node(stmt)
            if node["update"] is not None:
                write(emit_expr(node["update"]))
            indent -= 1
        elif t == "ExprStmt":
            write(emit_expr(node["expr"]))

    for stmt in ast["body"]:
        gen_node(stmt)
    return "\n".join(code).strip() + "\n"


def typescript_codegen(ast):
    code = []
    indent = 0

    def write(line):
        code.append(("    " * indent) + line)

    def gen_node(node):
        nonlocal indent
        t = node["type"]
        if t == "Function":
            params = ", ".join(f"{name}: number" for name in node["params"])
            write(f"function {node['name']}({params}): number {{")
            indent += 1
            for stmt in node["body"]:
                gen_node(stmt)
            indent -= 1
            write("}")
            code.append("")
        elif t == "Declaration":
            write(f"let {node['var']}: number = {emit_expr(node['value'])};")
        elif t == "If":
            write(f"if ({emit_expr(node['condition'])}) {{")
            indent += 1
            for stmt in node["body"]:
                gen_node(stmt)
            indent -= 1
            write("}")
            if node.get("else_body"):
                write("else {")
                indent += 1
                for stmt in node["else_body"]:
                    gen_node(stmt)
                indent -= 1
                write("}")
        elif t == "Print":
            write(f"console.log({emit_expr(node['value'])});")
        elif t == "Scan":
            write(f"// scanf target: {scan_target(node['value'])};")
        elif t == "Return":
            write(f"return {emit_expr(node['value'])};")
        elif t == "Assignment":
            write(f"{emit_expr(node['target'])} = {emit_expr(node['value'])};")
        elif t == "For":
            init = ""
            if node["init"] is not None:
                if node["init"]["type"] == "Declaration":
                    init = f"let {node['init']['var']}: number = {emit_expr(node['init']['value'])}"
                elif node["init"]["type"] == "Assignment":
                    init = f"{emit_expr(node['init']['target'])} = {emit_expr(node['init']['value'])}"
                else:
                    init = emit_expr(node["init"]["expr"])
            cond = emit_expr(node["condition"])
            update = emit_expr(node["update"]) if node["update"] else ""
            write(f"for ({init}; {cond}; {update}) {{")
            indent += 1
            for stmt in node["body"]:
                gen_node(stmt)
            indent -= 1
            write("}")
        elif t == "ExprStmt":
            write(f"{emit_expr(node['expr'])};")

    for stmt in ast["body"]:
        gen_node(stmt)
    return "\n".join(code).strip() + "\n"


def javascript_codegen(ast):
    code = []
    indent = 0

    def write(line):
        code.append(("    " * indent) + line)

    def gen_node(node):
        nonlocal indent
        t = node["type"]
        if t == "Function":
            params = ", ".join(node["params"])
            write(f"function {node['name']}({params}) {{")
            indent += 1
            for stmt in node["body"]:
                gen_node(stmt)
            indent -= 1
            write("}")
            code.append("")
        elif t == "Declaration":
            write(f"let {node['var']} = {emit_expr(node['value'])};")
        elif t == "If":
            write(f"if ({emit_expr(node['condition'])}) {{")
            indent += 1
            for stmt in node["body"]:
                gen_node(stmt)
            indent -= 1
            write("}")
            if node.get("else_body"):
                write("else {")
                indent += 1
                for stmt in node["else_body"]:
                    gen_node(stmt)
                indent -= 1
                write("}")
        elif t == "Print":
            write(f"console.log({emit_expr(node['value'])});")
        elif t == "Scan":
            write(f"// scanf target: {scan_target(node['value'])};")
        elif t == "Return":
            write(f"return {emit_expr(node['value'])};")
        elif t == "Assignment":
            write(f"{emit_expr(node['target'])} = {emit_expr(node['value'])};")
        elif t == "For":
            init = ""
            if node["init"] is not None:
                if node["init"]["type"] == "Declaration":
                    init = f"let {node['init']['var']} = {emit_expr(node['init']['value'])}"
                elif node["init"]["type"] == "Assignment":
                    init = f"{emit_expr(node['init']['target'])} = {emit_expr(node['init']['value'])}"
                else:
                    init = emit_expr(node["init"]["expr"])
            cond = emit_expr(node["condition"])
            update = emit_expr(node["update"]) if node["update"] else ""
            write(f"for ({init}; {cond}; {update}) {{")
            indent += 1
            for stmt in node["body"]:
                gen_node(stmt)
            indent -= 1
            write("}")
        elif t == "ExprStmt":
            write(f"{emit_expr(node['expr'])};")

    for stmt in ast["body"]:
        gen_node(stmt)
    return "\n".join(code).strip() + "\n"


def c_codegen(ast):
    code = ["#include <stdio.h>", ""]
    indent = 0

    def write(line):
        code.append(("    " * indent) + line)

    def gen_node(node):
        nonlocal indent
        t = node["type"]
        if t == "Function":
            params = ", ".join(f"int {name}" for name in node["params"])
            write(f"int {node['name']}({params}) {{")
            indent += 1
            for stmt in node["body"]:
                gen_node(stmt)
            indent -= 1
            write("}")
            code.append("")
        elif t == "Declaration":
            write(f"int {node['var']} = {emit_expr(node['value'])};")
        elif t == "If":
            write(f"if ({emit_expr(node['condition'])}) {{")
            indent += 1
            for stmt in node["body"]:
                gen_node(stmt)
            indent -= 1
            write("}")
            if node.get("else_body"):
                write("else {")
                indent += 1
                for stmt in node["else_body"]:
                    gen_node(stmt)
                indent -= 1
                write("}")
        elif t == "Print":
            write(f'printf("%d\\n", {emit_expr(node["value"])});')
        elif t == "Scan":
            write(f'scanf("%d", &{scan_target(node["value"])});')
        elif t == "Return":
            write(f"return {emit_expr(node['value'])};")
        elif t == "Assignment":
            write(f"{emit_expr(node['target'])} = {emit_expr(node['value'])};")
        elif t == "For":
            init = ""
            if node["init"] is not None:
                if node["init"]["type"] == "Declaration":
                    init = f"int {node['init']['var']} = {emit_expr(node['init']['value'])}"
                elif node["init"]["type"] == "Assignment":
                    init = f"{emit_expr(node['init']['target'])} = {emit_expr(node['init']['value'])}"
                else:
                    init = emit_expr(node["init"]["expr"])
            cond = emit_expr(node["condition"])
            update = emit_expr(node["update"]) if node["update"] else ""
            write(f"for ({init}; {cond}; {update}) {{")
            indent += 1
            for stmt in node["body"]:
                gen_node(stmt)
            indent -= 1
            write("}")
        elif t == "ExprStmt":
            write(f"{emit_expr(node['expr'])};")

    for stmt in ast["body"]:
        gen_node(stmt)
    return "\n".join(code).strip() + "\n"


codegens = {
    "python": python_codegen,
    "typescript": typescript_codegen,
    "javascript": javascript_codegen,
    "c": c_codegen,
}


def transpile(source_code, source_lang="c", target_lang="python"):
    if source_lang == "c":
        lexer = CLexerConfig().build()
        parser = yacc.yacc(module=CParserConfig(), debug=False, write_tables=False)
    elif source_lang == "js":
        lexer = JSLexerConfig().build()
        parser = yacc.yacc(module=JSParserConfig(), debug=False, write_tables=False)
    else:
        raise ValueError("Unsupported source language. Use 'c' or 'js'.")

    ast = parser.parse(source_code, lexer=lexer)
    if target_lang not in codegens:
        raise ValueError("Unsupported target language.")
    return codegens[target_lang](ast)

# --- Test Code ---
if __name__ == "__main__":
    c_code = """
    int add(int a, int b) {
        return a + b;
    }
    int fibonacci(int n) {
        if (n < 2) {
            return n;
        }
        return fibonacci(n - 1) + fibonacci(n - 2);
    }
    int main() {
        printf("%d\\n", add(10, 20));
        printf("%d\\n", fibonacci(7));
        return 0;
    }
    """
    print(transpile(c_code, "c", "python"))
