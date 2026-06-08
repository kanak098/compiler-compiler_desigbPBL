import ply.lex as lex
import ply.yacc as yacc

# --- JS Lexer ---
class JSLexerConfig:
    tokens = (
        "FUNCTION",
        "RETURN",
        "VAR",
        "LET",
        "CONST",
        "IF",
        "CONSOLE",
        "DOT",
        "LOG",
        "ID",
        "NUMBER",
        "EQUALS",
        "LESS",
        "SEMI",
        "LPAREN",
        "RPAREN",
        "PLUS",
        "MINUS",
        "LBRACE",
        "RBRACE",
        "COMMA",
    )

    # Token definitions
    t_ID = r'[a-zA-Z_][a-zA-Z0-9_]*'
    t_NUMBER = r'\d+'
    t_EQUALS = r'='
    t_LESS = r'<'
    t_SEMI = r';'
    t_LPAREN = r'\('
    t_RPAREN = r'\)'
    t_PLUS = r'\+'
    t_MINUS = r'-'
    t_LBRACE = r'\{'
    t_RBRACE = r'\}'
    t_COMMA = r','
    t_ignore = ' \t'

    def t_newline(self, t):
        r'\n+'
        t.lexer.lineno += len(t.value)

    def t_VAR(self, t):
        r'var'
        return t

    def t_FUNCTION(self, t):
        r'function'
        return t

    def t_RETURN(self, t):
        r'return'
        return t

    def t_LET(self, t):
        r'let'
        return t

    def t_CONST(self, t):
        r'const'
        return t

    def t_IF(self, t):
        r'if'
        return t

    def t_CONSOLE(self, t):
        r'console'
        return t

    def t_DOT(self, t):
        r'\.'
        return t

    def t_LOG(self, t):
        r'log'
        return t

    def t_error(self, t):
        print(f"Illegal character: {t.value[0]}")
        t.lexer.skip(1)

    def build(self):
        return lex.lex(module=self)

# --- JS Parser ---
class JSParserConfig:
    def __init__(self):
        self.tokens = JSLexerConfig.tokens
        self.precedence = (
            ('left', 'LESS'),
            ('left', 'PLUS', 'MINUS'),
            ('left', 'DOT'),
        )

    def p_program(self, p):
        '''program : statements'''
        p[0] = {"type": "Program", "body": p[1]}

    def p_statements(self, p):
        '''statements : statement
                      | statements statement
                      | '''
        p[0] = [p[1]] if len(p) == 2 else p[1] + [p[2]] if len(p) == 3 else []

    def p_statement_declaration(self, p):
        '''statement : VAR ID EQUALS expression SEMI
                     | LET ID EQUALS expression SEMI
                     | CONST ID EQUALS expression SEMI'''
        p[0] = {"type": "Declaration", "var": p[2], "value": p[4]}

    def p_statement_function(self, p):
        '''statement : FUNCTION ID LPAREN params RPAREN LBRACE statements RBRACE'''
        p[0] = {"type": "Function", "name": p[2], "params": p[4], "body": p[7]}

    def p_statement_return(self, p):
        '''statement : RETURN expression SEMI'''
        p[0] = {"type": "Return", "value": p[2]}

    def p_statement_expr(self, p):
        '''statement : expression SEMI'''
        p[0] = {"type": "ExprStmt", "expr": p[1]}

    def p_params(self, p):
        '''params : ID
                  | params COMMA ID
                  | '''
        if len(p) == 2:
            p[0] = [p[1]]
        elif len(p) == 4:
            p[0] = p[1] + [p[3]]
        else:
            p[0] = []

    def p_expression_binary(self, p):
        '''expression : expression PLUS expression
                      | expression MINUS expression
                      | expression LESS expression'''
        p[0] = {"type": "BinaryOp", "op": p[2], "left": p[1], "right": p[3]}

    def p_expression_group(self, p):
        '''expression : LPAREN expression RPAREN'''
        p[0] = p[2]

    def p_expression_call(self, p):
        '''expression : ID LPAREN arguments RPAREN'''
        p[0] = {"type": "Call", "name": p[1], "args": p[3]}

    def p_arguments(self, p):
        '''arguments : expression
                     | arguments COMMA expression
                     | '''
        if len(p) == 2:
            p[0] = [p[1]]
        elif len(p) == 4:
            p[0] = p[1] + [p[3]]
        else:
            p[0] = []

    def p_expression_number(self, p):
        '''expression : NUMBER'''
        p[0] = {"type": "Number", "value": int(p[1])}

    def p_expression_identifier(self, p):
        '''expression : ID'''
        p[0] = {"type": "Identifier", "name": p[1]}

    def p_statement_if(self, p):
        '''statement : IF LPAREN expression RPAREN statement
                     | IF LPAREN expression RPAREN LBRACE statements RBRACE'''
        if len(p) == 6:
            p[0] = {"type": "If", "condition": p[3], "body": [p[5]]}
        else:
            p[0] = {"type": "If", "condition": p[3], "body": p[6]}

    def p_statement_print(self, p):
        '''statement : CONSOLE DOT LOG LPAREN expression RPAREN SEMI'''
        p[0] = {"type": "Print", "value": p[5]}

    def p_error(self, p):
        if p:
            raise Exception(f"Syntax error at '{p.value}' on line {p.lineno}")
        else:
            raise Exception("Syntax error: Unexpected end of input")
