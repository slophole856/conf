#!/usr/bin/env python3
import argparse
import sys
import re
from dataclasses import dataclass
import yaml
from typing import List, Union, Tuple, Any, Dict

TokenType = str

@dataclass
class Token:
    type: TokenType
    value: str
    line: int
    col: int

class LexerError(Exception):
    pass

class Lexer:
    def __init__(self, text: str):
        self.text = text
        self.pos = 0
        self.line = 1
        self.col = 1
        self.len = len(text)

    def current(self):
        if self.pos >= self.len:
            return ''
        return self.text[self.pos]

    def advance(self, n=1):
        for _ in range(n):
            if self.pos < self.len:
                ch = self.text[self.pos]
                self.pos += 1
                if ch == '\n':
                    self.line += 1
                    self.col = 1
                else:
                    self.col += 1

    def match(self, pattern, consume=True):
        m = re.match(pattern, self.text[self.pos:])
        if not m:
            return None
        if consume:
            span = m.span()
            text = m.group(0)
            lines = text.split('\n')
            last_line_len = len(lines[-1])
            for ch in text:
                if ch == '\n':
                    self.line += 1
                    self.col = 1
                else:
                    self.col += 1
            self.pos += len(text)
        return m

    def skip_whitespace(self):
        while True:
            ch = self.current()
            if ch == '':
                return
            if ch.isspace():
                self.advance()
                continue
            if ch == "'":
                while self.current() and self.current() != '\n':
                    self.advance()
                continue
            if ch == '#' and self.text[self.pos:self.pos+2] == '#[':
                self.advance(2)
                found = False
                while self.current():
                    if self.current() == ']' and self.text[self.pos:self.pos+2] == ']#':
                        self.advance(2)
                        found = True
                        break
                    self.advance()
                if not found:
                    raise LexerError(f"Unterminated multiline comment at line {self.line} col {self.col}")
                continue
            break

    def tokenize(self) -> List[Token]:
        tokens: List[Token] = []
        while True:
            self.skip_whitespace()
            ch = self.current()
            if ch == '':
                tokens.append(Token('EOF', '', self.line, self.col))
                return tokens

            if self.text[self.pos:self.pos+2] == '!{':
                tokens.append(Token('BANGL', '!{', self.line, self.col))
                self.advance(2)
                continue
            if ch == '}':
                tokens.append(Token('RBRACE', '}', self.line, self.col))
                self.advance()
                continue
            if ch == '(':
                tokens.append(Token('LPAREN', '(', self.line, self.col))
                self.advance()
                continue
            if ch == ')':
                tokens.append(Token('RPAREN', ')', self.line, self.col))
                self.advance()
                continue
            if ch == ',':
                tokens.append(Token('COMMA', ',', self.line, self.col))
                self.advance()
                continue
            if ch == '=':
                tokens.append(Token('EQ', '=', self.line, self.col))
                self.advance()
                continue

            if self.text[self.pos:self.pos+2] == '@"':
                start_line, start_col = self.line, self.col
                self.advance(2)
                s = ''
                while True:
                    c = self.current()
                    if c == '':
                        raise LexerError(f"Unterminated string starting at line {start_line} col {start_col}")
                    if c == '"':
                        self.advance()
                        break
                    if c == '\\':
                        if self.pos + 1 >= self.len:
                            raise LexerError(f"Unterminated escape in string at line {self.line} col {self.col}")
                        nxt = self.text[self.pos+1]
                        if nxt == 'n':
                            s += '\n'
                            self.advance(2)
                        elif nxt == '\\':
                            s += '\\'
                            self.advance(2)
                        elif nxt == '"':
                            s += '"'
                            self.advance(2)
                        else:
                            s += nxt
                            self.advance(2)
                    else:
                        s += c
                        self.advance()
                tokens.append(Token('STRING', s, start_line, start_col))
                continue

            m = re.match(r'\d*\.\d+', self.text[self.pos:])
            if m:
                val = m.group(0)
                tokens.append(Token('NUMBER', val, self.line, self.col))
                self.advance(len(val))
                continue

            m = re.match(r'[a-z_]+', self.text[self.pos:])
            if m:
                val = m.group(0)
                tokens.append(Token('IDENT', val, self.line, self.col))
                self.advance(len(val))
                continue

            raise LexerError(f"Unexpected character '{ch}' at line {self.line} col {self.col}")

class ParseError(Exception):
    pass

Value = Any

class Parser:
    def __init__(self, tokens: List[Token]):
        self.tokens = tokens
        self.i = 0
        self.cur = tokens[0]

    def error(self, msg):
        raise ParseError(f"{msg} at line {self.cur.line} col {self.cur.col}")

    def eat(self, ttype):
        if self.cur.type == ttype:
            tok = self.cur
            self.i += 1
            self.cur = self.tokens[self.i]
            return tok
        self.error(f"Expected {ttype}, got {self.cur.type}")

    def parse(self) -> Dict[str, Value]:
        env_consts: Dict[str, Value] = {}
        config: Dict[str, Value] = {}

        while self.cur.type != 'EOF':
            if self.cur.type == 'IDENT' and self.cur.value == 'let':
                # let name = value
                self.eat('IDENT')  # let
                if self.cur.type != 'IDENT':
                    self.error("Expected identifier after let")
                name = self.eat('IDENT').value
                self.eat('EQ')
                val = self.parse_value(env_consts)
                env_consts[name] = val
                continue
            elif self.cur.type == 'IDENT':
                # assignment: name = value
                name = self.eat('IDENT').value
                self.eat('EQ')
                val = self.parse_value(env_consts)
                config[name] = val
                continue
            else:
                self.error("Expected 'let' or identifier to start statement")
        return config

    def parse_value(self, env_consts: Dict[str, Value]) -> Value:
        if self.cur.type == 'NUMBER':
            tok = self.eat('NUMBER')
            return float(tok.value)
        if self.cur.type == 'STRING':
            tok = self.eat('STRING')
            return tok.value
        if self.cur.type == 'IDENT' and self.cur.value == 'list':
            # parse array: list( val, val, ... )
            self.eat('IDENT')  # list
            self.eat('LPAREN')
            arr = []
            if self.cur.type == 'RPAREN':
                self.eat('RPAREN')
                return arr
            while True:
                v = self.parse_value(env_consts)
                arr.append(v)
                if self.cur.type == 'COMMA':
                    self.eat('COMMA')
                    continue
                elif self.cur.type == 'RPAREN':
                    self.eat('RPAREN')
                    break
                else:
                    self.error("Expected ',' or ')' in list()")
            return arr
        if self.cur.type == 'BANGL':
            # parse !{ ... } postfix expression for const-eval
            self.eat('BANGL')
            # collect tokens until RBRACE
            toklist: List[Token] = []
            while self.cur.type != 'RBRACE' and self.cur.type != 'EOF':
                toklist.append(self.cur)
                self.i += 1
                self.cur = self.tokens[self.i]
            if self.cur.type != 'RBRACE':
                self.error("Unterminated !{ expression")
            self.eat('RBRACE')
            return self.evaluate_postfix(toklist, env_consts)
        # allow using a previously defined const ident directly as a value
        if self.cur.type == 'IDENT':
            # treat as name referencing const if present
            name = self.eat('IDENT').value
            if name in env_consts:
                return env_consts[name]
            else:
                self.error(f"Unknown identifier '{name}' (use let to define constants)")
        self.error("Unexpected token while parsing value")

    def evaluate_postfix(self, toks: List[Token], env_consts: Dict[str, Value]) -> Value:
        stack: List[Value] = []

        def token_repr(t: Token):
            return f"{t.type}('{t.value}')"

        j = 0
        N = len(toks)
        while j < N:
            t = toks[j]
            if t.type == 'NUMBER':
                stack.append(float(t.value))
                j += 1
                continue
            if t.type == 'STRING':
                stack.append(t.value)
                j += 1
                continue
            if t.type == 'IDENT':
                val = t.value
                # check function call pattern: IDENT LPAREN RPAREN
                if (j + 2 < N) and toks[j+1].type == 'LPAREN' and toks[j+2].type == 'RPAREN':
                    fname = val
                    # consume three tokens
                    j += 3
                    # apply function
                    if fname == 'concat':
                        if len(stack) < 2:
                            raise ParseError(f"concat() requires 2 args at line {t.line} col {t.col}")
                        b = stack.pop()
                        a = stack.pop()
                        stack.append(str(a) + str(b))
                        continue
                    elif fname == 'max':
                        if len(stack) < 2:
                            raise ParseError(f"max() requires 2 numeric args at line {t.line} col {t.col}")
                        b = stack.pop()
                        a = stack.pop()
                        try:
                            stack.append(max(float(a), float(b)))
                        except Exception:
                            raise ParseError(f"max() arguments must be numbers at line {t.line} col {t.col}")
                        continue
                    else:
                        raise ParseError(f"Unknown function '{fname}()' at line {t.line} col {t.col}")
                # else if ident is a const name
                if val in env_consts:
                    stack.append(env_consts[val])
                    j += 1
                    continue
                if val in ['+', '-', '*', '/']:
                    if len(stack) < 2:
                        raise ParseError(f"Operator '{val}' needs two operands at line {t.line} col {t.col}")
                    b = stack.pop()
                    a = stack.pop()
                    try:
                        if val == '+':
                            stack.append(a + b)
                        elif val == '-':
                            stack.append(a - b)
                        elif val == '*':
                            stack.append(a * b)
                        elif val == '/':
                            stack.append(a / b)
                    except Exception:
                        # try numeric conversion
                        try:
                            aa = float(a)
                            bb = float(b)
                            if val == '+':
                                stack.append(aa + bb)
                            elif val == '-':
                                stack.append(aa - bb)
                            elif val == '*':
                                stack.append(aa * bb)
                            elif val == '/':
                                stack.append(aa / bb)
                        except Exception:
                            raise ParseError(f"Operator '{val}' on non-numeric operands at line {t.line} col {t.col}")
                    j += 1
                    continue
                raise ParseError(f"Unknown identifier '{val}' inside !{{...}} at line {t.line} col {t.col}")
            raise ParseError(f"Unexpected token {token_repr(t)} inside !{{...}} at line {t.line} col {t.col}")

        if len(stack) != 1:
            raise ParseError(f"Postfix expression did not reduce to single value (stack={stack})")
        return stack[0]
    
def parse_and_emit_yaml(text: str) -> Tuple[int, str]:
    try:
        lexer = Lexer(text)
        tokens = lexer.tokenize()
    except LexerError as e:
        return 2, f"Lexical error: {e}\n"

    try:
        parser = Parser(tokens)
        config = parser.parse()
    except ParseError as e:
        return 2, f"Syntax error: {e}\n"

    try:
        y = yaml.safe_dump(config, sort_keys=False, allow_unicode=True)
    except Exception as e:
        return 2, f"YAML error: {e}\n"
    return 0, y

def main():
    ap = argparse.ArgumentParser(description="Convert educational config language -> YAML")
    ap.add_argument('infile', help='input file path')
    args = ap.parse_args()

    try:
        with open(args.infile, 'r', encoding='utf-8') as f:
            text = f.read()
    except Exception as e:
        print(f"Error opening file: {e}", file=sys.stderr)
        sys.exit(1)

    code, out = parse_and_emit_yaml(text)
    if code != 0:
        print(out, file=sys.stderr)
        sys.exit(code)
    print(out, end='')

import unittest

class TestLexerParser(unittest.TestCase):
    def run_to_yaml(self, s):
        code, out = parse_and_emit_yaml(s)
        if code != 0:
            raise AssertionError(f"Parsing failed: {out}")
        return out

    def test_basic_number_string(self):
        s = 'a = 12.5\nb = @"hello"\n'
        y = self.run_to_yaml(s)
        self.assertIn('a: 12.5', y)
        self.assertIn("b: \"hello\"", y)

    def test_list_empty_and_values(self):
        s = 'x = list()\ny = list(1.0, @"two")\n'
        y = self.run_to_yaml(s)
        self.assertIn('x: []', y)
        self.assertIn('- 1.0', y)
        self.assertIn('- "two"', y)

    def test_let_and_const_use(self):
        s = 'let pi = 3.14\na = pi\n'
        y = self.run_to_yaml(s)
        self.assertIn('a: 3.14', y)

    def test_postfix_concat_and_max(self):
        # create consts and compute with !{ ... }
        s = """
        let s1 = @"hello"
        let s2 = @" world"
        let c = !{ s1 s2 concat() }
        a = !{ 3.0 4.0 max() }
        b = !{ 2.0 3.0 + }
        """
        code, out = parse_and_emit_yaml(s)
        self.assertEqual(code, 0, out)
        self.assertIn('c: "hello world"', out)
        self.assertIn('a: 4.0', out)

    def test_comments(self):
        s = """
        ' single-line
        #[ multi
        comment ]#
        x = @"ok"
        """
        y = self.run_to_yaml(s)
        self.assertIn('x: "ok"', y)

    def test_errors_unknown_ident(self):
        s = 'a = b\n'
        code, out = parse_and_emit_yaml(s)
        self.assertNotEqual(code, 0)
        self.assertIn("Unknown identifier 'b'", out)

    def test_unterminated_string(self):
        s = 'a = @"no end\n'
        code, out = parse_and_emit_yaml(s)
        self.assertNotEqual(code, 0)

if __name__ == '__main__':
    main()
