import sys
import math
import re
import shutil
import subprocess
import tempfile

INT64_MIN = -(1 << 63)
INT64_MAX = (1 << 63) - 1

# Token classes corresponding to the scanner
class Token:
    def __init__(self, pos, cls, val=None):
        self.pos = pos
        self.cls = cls
        self.val = val

    def __repr__(self):
        if self.val is not None:
            return f"Token {self.pos} ({self.cls} {self.val!r})"
        return f"Token {self.pos} {self.cls}"

def scan(source):
    tokens = []
    lines = source.splitlines(keepends=True)
    line_num = 1
    for line in lines:
        col = 1
        i = 0
        while i < len(line):
            c = line[i]
            # Whitespace
            if c in ' \t\r\n':
                i += 1
                col += 1
                continue
            # Comment
            if c == '#':
                break
            pos = f"(AlexPn 0 {line_num} {col})"
            # Two-char operators
            two = line[i:i+2]
            if two == '<=':
                tokens.append(Token(pos, 'LessEqual'))
                i += 2; col += 2; continue
            elif two == '>=':
                tokens.append(Token(pos, 'GreaterEqual'))
                i += 2; col += 2; continue
            elif two == '==':
                tokens.append(Token(pos, 'Equal'))
                i += 2; col += 2; continue
            elif two == '!=':
                tokens.append(Token(pos, 'NotEqual'))
                i += 2; col += 2; continue
            elif two == '+=':
                tokens.append(Token(pos, 'PlusAssign'))
                i += 2; col += 2; continue
            elif two == '-=':
                tokens.append(Token(pos, 'MinusAssign'))
                i += 2; col += 2; continue
            elif two == '*=':
                tokens.append(Token(pos, 'MultAssign'))
                i += 2; col += 2; continue
            elif two == '/=':
                tokens.append(Token(pos, 'DivAssign'))
                i += 2; col += 2; continue
            elif two == '**':
                tokens.append(Token(pos, 'Power'))
                i += 2; col += 2; continue
            elif two == '++':
                tokens.append(Token(pos, 'MatrixAdd'))
                i += 2; col += 2; continue

            # Single char operators & punctuation
            if c == '{': tokens.append(Token(pos, 'OpenBrace')); i += 1; col += 1; continue
            if c == '}': tokens.append(Token(pos, 'CloseBrace')); i += 1; col += 1; continue
            if c == '(': tokens.append(Token(pos, 'OpenParen')); i += 1; col += 1; continue
            if c == ')': tokens.append(Token(pos, 'CloseParen')); i += 1; col += 1; continue
            if c == '[': tokens.append(Token(pos, 'OpenBracket')); i += 1; col += 1; continue
            if c == ']': tokens.append(Token(pos, 'CloseBracket')); i += 1; col += 1; continue
            if c == ',': tokens.append(Token(pos, 'Comma')); i += 1; col += 1; continue
            if c == ';': tokens.append(Token(pos, 'SemiColon')); i += 1; col += 1; continue
            if c == ':': tokens.append(Token(pos, 'Colon')); i += 1; col += 1; continue
            if c == '=': tokens.append(Token(pos, 'Assign')); i += 1; col += 1; continue
            if c == '+': tokens.append(Token(pos, 'Plus')); i += 1; col += 1; continue
            if c == '-': tokens.append(Token(pos, 'Minus')); i += 1; col += 1; continue
            if c == '*': tokens.append(Token(pos, 'Multiply')); i += 1; col += 1; continue
            if c == '/': tokens.append(Token(pos, 'Divide')); i += 1; col += 1; continue
            if c == '%': tokens.append(Token(pos, 'Modulo')); i += 1; col += 1; continue
            if c == '@': tokens.append(Token(pos, 'MatrixMult')); i += 1; col += 1; continue
            if c == '^': tokens.append(Token(pos, 'Caret')); i += 1; col += 1; continue
            if c == '<': tokens.append(Token(pos, 'Less')); i += 1; col += 1; continue
            if c == '>': tokens.append(Token(pos, 'Greater')); i += 1; col += 1; continue

            # String literal
            if c == '"':
                m = re.match(r'"([^"\\\n]*)"', line[i:])
                if m:
                    content = m.group(1)
                    tokens.append(Token(pos, 'StringLiteral', content))
                    i += len(m.group(0))
                    col += len(m.group(0))
                    continue
                else:
                    raise SyntaxError(f"Unclosed string literal at {line_num}:{col}")

            # Digits
            if c.isdigit():
                m = re.match(r'(\d+\.\d+|\d+)', line[i:])
                val_str = m.group(1)
                if '.' in val_str:
                    fval = float(val_str)
                    if not math.isfinite(fval):
                        tokens.append(Token(pos, 'LexicalError', f"numeric limit exceeded: float literal {val_str} exceeds 64-bit floating-point range"))
                    else:
                        tokens.append(Token(pos, 'FloatLiteral', fval))
                else:
                    ival = int(val_str)
                    if ival > INT64_MAX:
                        tokens.append(Token(pos, 'LexicalError', f"numeric limit exceeded: integer literal {val_str} exceeds 64-bit signed int range (max {INT64_MAX})"))
                    else:
                        tokens.append(Token(pos, 'IntLiteral', ival))
                i += len(val_str)
                col += len(val_str)
                continue

            # Identifier or keyword
            if c.isalpha() or c == '_':
                m = re.match(r'[a-zA-Z_][a-zA-Z0-9_]*', line[i:])
                ident = m.group(0)
                kw_map = {
                    'def': 'Def',
                    'model': 'Model',
                    'enum': 'Enum',
                    'const': 'Const',
                    'if': 'If',
                    'else': 'Else',
                    'for': 'For',
                    'while': 'While',
                    'return': 'Return',
                    'print': 'Print',
                    'and': 'And',
                    'or': 'Or',
                    'not': 'Not',
                    'in': 'In',
                    'cat': 'Cat',
                    'true': ('BoolLiteral', True),
                    'false': ('BoolLiteral', False)
                }
                if ident in kw_map:
                    mapped = kw_map[ident]
                    if isinstance(mapped, tuple):
                        tokens.append(Token(pos, mapped[0], mapped[1]))
                    else:
                        tokens.append(Token(pos, mapped))
                else:
                    tokens.append(Token(pos, 'Identifier', ident))
                i += len(ident)
                col += len(ident)
                continue

            # Lexical error
            tokens.append(Token(pos, 'LexicalError', c))
            i += 1
            col += 1
        line_num += 1
    return tokens

import os

def find_file(fn):
    if os.path.exists(fn):
        return fn
    alt = os.path.join("corbieProgrammingLanguage", fn)
    if os.path.exists(alt):
        return alt
    raise FileNotFoundError(f"File {fn} not found")

# Test scan of quickSortV1.pe and quickSortV2.pe
with open(find_file("quickSortV1.pe")) as f:
    v1_toks = scan(f.read())
print(f"quickSortV1 tokens scanned: {len(v1_toks)}")

with open(find_file("quickSortV2.pe")) as f:
    v2_toks = scan(f.read())
print(f"quickSortV2 tokens scanned: {len(v2_toks)}")

class SemanticError(Exception):
    pass

class RuntimeEvalError(Exception):
    pass

BUILTINS = {
    "input":     ((0, 1), "TDynamic"),
    "len":       ((1, 1), "TInt"),
    "split":     ((2, 2), ("TList", "ShapeUnknown")),
    "zeros":     ((1, None), ("TList", "ShapeUnknown")),
    "ones":      ((1, None), ("TList", "ShapeUnknown")),
    "reshape":   ((2, 2), ("TList", "ShapeUnknown")),
    "dot":       ((2, 2), "TDynamic"),
    "to_int":    ((1, 1), "TInt"),
    "to_float":  ((1, 1), "TFloat"),
    "to_string": ((1, 1), "TString"),
    "to_bool":   ((1, 1), "TBool"),
    "int":       ((1, 1), "TInt"),
    "float":     ((1, 1), "TFloat"),
    "str":       ((1, 1), "TString"),
    "bool":      ((1, 1), "TBool"),
}

# Parser + Semantic Analyzer mimicking Parsec combinators and ParserState (6 fields)
class Parser:
    def __init__(self, tokens):
        self.tokens = tokens
        self.pos = 0
        self.symtable = []          # [(Token(..., 'escopo#nome'), Token, is_const)]
        self.scope_stack = ["global"]
        self.scope_counter = 0
        self.var_types = {}
        self.func_sigs = dict(BUILTINS)   # {key: ((min_args, max_args), ret_type)}
        self.func_return = None     # None = outside func; (None,) = inside func no return expr; (typ,) = inferred return type

    def current(self):
        if self.pos < len(self.tokens):
            return self.tokens[self.pos]
        return None

    def match(self, cls, val=None):
        tok = self.current()
        if tok and tok.cls == cls:
            if val is None or tok.val == val:
                self.pos += 1
                return tok
        return None

    def expect(self, cls, val=None):
        tok = self.match(cls, val)
        if not tok:
            cur = self.current()
            raise SyntaxError(f"Expected {cls} {val or ''}, got {cur} at token {self.pos}")
        return tok

    def current_scope(self):
        return self.scope_stack[0] if self.scope_stack else "global"

    def enter_named_scope(self, name):
        if not self.scope_stack:
            self.scope_stack = ["global"]
        self.scope_stack.insert(0, f"{self.scope_stack[0]}.{name}")

    def enter_anon_scope(self, prefix):
        if not self.scope_stack:
            self.scope_stack = ["global"]
        self.scope_counter += 1
        self.scope_stack.insert(0, f"{self.scope_stack[0]}.{prefix}_{self.scope_counter}")

    def exit_scope(self):
        if len(self.scope_stack) > 1:
            self.scope_stack.pop(0)
        elif not self.scope_stack:
            self.scope_stack = ["global"]

    def symtable_lookup_scoped(self, name):
        for scope in self.scope_stack:
            key = f"{scope}#{name}"
            for entry in self.symtable:
                if entry[0].val == key:
                    return (key, entry)
        return None

    def lookup_by_key(self, key):
        for entry in self.symtable:
            if entry[0].val == key:
                return entry
        return None

    def is_const_key(self, key):
        entry = self.lookup_by_key(key)
        return bool(entry and entry[2])

    def is_zero_token(self, tok):
        return tok.cls in ('IntLiteral', 'FloatLiteral') and tok.val == 0

    def is_const_zero_key(self, key):
        entry = self.lookup_by_key(key)
        return bool(entry and entry[2] and self.is_zero_token(entry[1]))

    def symtable_insert_scoped(self, name_tok, val_tok, typ="TDynamic", is_const=False):
        scope = self.current_scope()
        key = f"{scope}#{name_tok.val}"
        for t1, _, _ in self.symtable:
            if t1.val == key:
                raise SemanticError(f"Semantic error at {name_tok.pos}: variable already declared: {key}")
        scoped_tok = Token(name_tok.pos, 'Identifier', key)
        self.symtable.insert(0, (scoped_tok, val_tok, is_const))
        self.var_types[key] = typ
        return key

    def symtable_update_scoped(self, key, name_tok, val_tok, typ):
        for idx, (t1, _, is_const) in enumerate(self.symtable):
            if t1.val == key:
                if is_const:
                    raise SemanticError(f"cannot overwrite constant symbol: {key}")
                # Preserve original declaration key token t1
                self.symtable[idx] = (t1, val_tok, False)
                self.var_types[key] = typ
                return
        raise SemanticError(f"variable not found: {key}")

    def parse_program(self):
        stmts = []
        while self.current() is not None:
            if self.current().cls == 'CloseBrace':
                raise SyntaxError(f"Syntax error at {self.current().pos}: unexpected '}}' without matching '{{'")
            stmts.append(self.parse_stmt())
        return stmts

    def expect_semicolon_for(self, start_tok):
        if self.match('SemiColon'):
            return
        cur = self.current()
        if cur is None:
            raise SyntaxError(f"Syntax error at {start_tok.pos}: missing ';' at end of statement")
        raise SyntaxError(f"Syntax error at {start_tok.pos}: missing ';' before {cur}")

    def expect_open_brace(self, ctx, hdr_tok):
        tok = self.match('OpenBrace')
        if tok:
            return tok
        cur = self.current()
        if cur is None:
            raise SyntaxError(f"Syntax error at {hdr_tok.pos}: missing '{{' to open {ctx}")
        raise SyntaxError(f"Syntax error at {hdr_tok.pos}: missing '{{' to open {ctx} (found {cur})")

    def expect_close_brace(self, ctx, open_tok):
        tok = self.match('CloseBrace')
        if tok:
            return tok
        cur = self.current()
        if cur is None:
            raise SyntaxError(f"Syntax error at {open_tok.pos}: missing '}}' to close {ctx} opened at {open_tok.pos}")
        raise SyntaxError(f"Syntax error at {cur.pos}: missing '}}' to close {ctx} opened at {open_tok.pos} (found {cur})")

    def parse_block_stmts(self, ctx="block", hdr_tok=None):
        open_tok = self.expect_open_brace(ctx, hdr_tok or self.current() or Token("EOF", "EOF"))
        stmts = []
        while self.current() and self.current().cls != 'CloseBrace':
            stmts.append(self.parse_stmt())
        self.expect_close_brace(ctx, open_tok)
        return stmts

    def parse_scoped_block(self, prefix, ctx="block", hdr_tok=None):
        open_tok = self.expect_open_brace(ctx, hdr_tok or self.current() or Token("EOF", "EOF"))
        self.enter_anon_scope(prefix)
        stmts = []
        while self.current() and self.current().cls != 'CloseBrace':
            stmts.append(self.parse_stmt())
        self.expect_close_brace(ctx, open_tok)
        self.exit_scope()
        return stmts

    def parse_stmt(self):
        tok = self.current()
        if not tok:
            raise SyntaxError("Unexpected EOF")

        if tok.cls == 'Def':
            return self.parse_func_def()
        elif tok.cls == 'If':
            return self.parse_if()
        elif tok.cls == 'While':
            return self.parse_while()
        elif tok.cls == 'For':
            return self.parse_for()
        elif tok.cls == 'Return':
            return self.parse_return()
        elif tok.cls == 'Print' or (tok.cls == 'Identifier' and tok.val == 'print'):
            return self.parse_print()
        elif tok.cls == 'Const':
            return self.parse_const()
        elif tok.cls == 'Model':
            return self.parse_model()
        elif tok.cls == 'Enum':
            return self.parse_enum()
        else:
            next_tok = self.tokens[self.pos + 1] if self.pos + 1 < len(self.tokens) else None
            if tok.cls == 'Identifier' and next_tok and next_tok.cls == 'OpenParen':
                fc = self.parse_func_call()
                self.expect_semicolon_for(tok)
                self.check_func_call(fc[1], fc[2])
                return ('FuncCallStmt', fc)
            assign = self.parse_assign()
            self.expect_semicolon_for(tok)
            return ('AssignStmt', assign)

    def parse_const(self):
        const_tok = self.expect('Const')
        name_tok = self.expect('Identifier')
        self.expect('Assign')
        e, val_tok = self.parse_const_val()
        self.expect_semicolon_for(const_tok)
        typ, resolved_tok = self.check_const_expr(e, val_tok)
        self.symtable_insert_scoped(name_tok, resolved_tok, typ=typ, is_const=True)
        return ('ConstDecl', name_tok.val, e)

    def check_const_expr(self, e, val_tok):
        kind = e[0]
        if kind == 'LitExpr':
            cls, _ = e[1]
            typ = {'IntLiteral': 'TInt', 'FloatLiteral': 'TFloat', 'StringLiteral': 'TString', 'BoolLiteral': 'TBool'}[cls]
            return (typ, val_tok)
        if kind == 'VarExpr' and e[1][0] == 'SimpleVar':
            ref = e[1][1]
            found = self.symtable_lookup_scoped(ref)
            if not found:
                raise SemanticError(f"undeclared constant '{ref}'")
            key, (_, existing_val_tok, is_const) = found
            if not is_const:
                raise SemanticError(f"constant initializer '{ref}' is not a constant")
            if existing_val_tok.cls in ('Def', 'Model'):
                raise SemanticError(f"constant initializer '{ref}' is a function/model, not a constant value")
            return (self.var_types.get(key, 'TDynamic'), existing_val_tok)
        raise SemanticError("constant must be initialized with a literal or another constant")

    def parse_const_val(self):
        tok = self.current()
        if tok and tok.cls in ('Minus', 'Plus'):
            sign_tok = tok
            self.pos += 1
            num_tok = self.current()
            if num_tok and num_tok.cls in ('IntLiteral', 'FloatLiteral'):
                self.pos += 1
                val = -num_tok.val if sign_tok.cls == 'Minus' else num_tok.val
                resolved_tok = Token(sign_tok.pos, num_tok.cls, val)
                return (('LitExpr', (num_tok.cls, val)), resolved_tok)
            raise SyntaxError(f"Expected numeric literal after sign in const declaration, got {num_tok}")
        if tok and tok.cls in ('IntLiteral', 'FloatLiteral', 'StringLiteral', 'BoolLiteral'):
            self.pos += 1
            return (('LitExpr', (tok.cls, tok.val)), tok)
        elif tok and tok.cls == 'Identifier':
            self.pos += 1
            return (('VarExpr', ('SimpleVar', tok.val)), tok)
        raise SyntaxError(f"Expected literal or identifier in const declaration, got {tok}")

    def parse_model(self):
        model_tok = self.expect('Model')
        name_tok = self.expect('Identifier')
        self.symtable_insert_scoped(name_tok, model_tok, typ=f"TModel:{name_tok.val}", is_const=True)
        prev_ret = self.func_return
        self.func_return = None
        self.enter_named_scope(name_tok.val)
        body = self.parse_block_stmts(f"model '{name_tok.val}'", model_tok)
        self.exit_scope()
        self.func_return = prev_ret
        return ('ModelDef', name_tok.val, body)

    def parse_enum(self):
        enum_tok = self.expect('Enum')
        name_tok = self.expect('Identifier')
        open_tok = self.expect_open_brace(f"enum '{name_tok.val}'", enum_tok)
        members = [self.expect('Identifier')]
        while self.match('Comma'):
            members.append(self.expect('Identifier'))
        self.expect_close_brace(f"enum '{name_tok.val}'", open_tok)
        enum_t = f"TEnum:{name_tok.val}"
        self.symtable_insert_scoped(name_tok, enum_tok, typ=enum_t, is_const=True)
        for m in members:
            self.symtable_insert_scoped(m, enum_tok, typ=enum_t, is_const=True)
        return ('EnumDef', name_tok.val, [m.val for m in members])

    def parse_func_def(self):
        def_tok = self.expect('Def')
        name_tok = self.expect('Identifier')
        self.expect('OpenParen')
        param_toks = []
        if self.current() and self.current().cls == 'Identifier':
            param_toks.append(self.expect('Identifier'))
            while self.match('Comma'):
                param_toks.append(self.expect('Identifier'))
        self.expect('CloseParen')

        scoped_fn = f"{self.current_scope()}#{name_tok.val}"
        self.symtable_insert_scoped(name_tok, def_tok, typ="TDynamic", is_const=True)
        arity = (len(param_toks), len(param_toks))
        self.func_sigs[scoped_fn] = (arity, "TDynamic")

        prev_ret = self.func_return
        self.func_return = (None,)
        self.enter_named_scope(name_tok.val)
        for pt in param_toks:
            self.symtable_insert_scoped(pt, def_tok, typ="TDynamic", is_const=False)
        body = self.parse_block_stmts(f"function '{name_tok.val}'", def_tok)
        inferred_ret = self.func_return[0] if (self.func_return and self.func_return[0] is not None) else "TVoid"
        self.func_sigs[scoped_fn] = (arity, inferred_ret)
        self.exit_scope()
        self.func_return = prev_ret
        return ('FuncDef', name_tok.val, [pt.val for pt in param_toks], body)

    def parse_if(self):
        if_tok = self.expect('If')
        self.expect('OpenParen')
        cond = self.parse_logic_expr()
        self.expect('CloseParen')
        self.check_bool_condition('if', self.eval_expr(cond))
        then_b = self.parse_scoped_block('if', 'if block', if_tok)
        else_b = None
        else_tok = self.match('Else')
        if else_tok:
            if self.current() and self.current().cls == 'If':
                else_b = [self.parse_if()]
            else:
                else_b = self.parse_scoped_block('else', 'else block', else_tok)
        return ('IfStmt', cond, then_b, else_b)

    def parse_while(self):
        while_tok = self.expect('While')
        self.expect('OpenParen')
        cond = self.parse_logic_expr()
        self.expect('CloseParen')
        self.check_bool_condition('while', self.eval_expr(cond))
        body = self.parse_scoped_block('while', 'while loop', while_tok)
        return ('WhileStmt', cond, body)

    def parse_for(self):
        for_tok = self.expect('For')
        self.expect('OpenParen')
        t0 = self.current()
        t1 = self.tokens[self.pos + 1] if self.pos + 1 < len(self.tokens) else None
        if t0 and t0.cls == 'Identifier' and t1 and t1.cls == 'In':
            var_tok = self.expect('Identifier')
            in_tok = self.expect('In')
            src = self.parse_expr()
            self.expect('CloseParen')
            src_t = self.eval_expr(src)
            if not self.is_iterable(src_t):
                raise SemanticError(f"'for ... in' source must be iterable, got {src_t}")
            self.enter_anon_scope('for')
            self.symtable_insert_scoped(var_tok, in_tok, typ="TDynamic")
            body = self.parse_block_stmts('for-in loop', for_tok)
            self.exit_scope()
            return ('ForInStmt', var_tok.val, src, body)
        else:
            self.enter_anon_scope('for')
            init = self.parse_assign()
            self.expect_semicolon_for(for_tok)
            cond = self.parse_logic_expr()
            self.check_bool_condition('for', self.eval_expr(cond))
            self.expect_semicolon_for(for_tok)
            step = self.parse_assign()
            self.expect('CloseParen')
            body = self.parse_block_stmts('for loop', for_tok)
            self.exit_scope()
            return ('ForStmt', init, cond, step, body)

    def unify_return_types(self, t1, t2):
        if t1 == t2:
            return t1
        if t1 == 'TDynamic' or t2 == 'TDynamic':
            return 'TDynamic'
        if self.is_numeric(t1) and self.is_numeric(t2):
            return 'TFloat' if ('TFloat' in (t1, t2)) else 'TInt'
        if self.is_list(t1) and self.is_list(t2):
            return ('TList', 'ShapeUnknown')
        raise SemanticError(f"inconsistent return types in function: {t1} and {t2}")

    def parse_return(self):
        ret_tok = self.expect('Return')
        val = None
        if self.current() and self.current().cls != 'SemiColon':
            val = self.parse_logic_expr()
        self.expect_semicolon_for(ret_tok)
        if self.func_return is None:
            raise SemanticError(f"Semantic error at {ret_tok.pos}: 'return' statement not allowed outside of a function")
        if val is not None:
            ret_t = self.eval_expr(val)
            if ret_t == 'TVoid':
                raise SemanticError(f"Semantic error at {ret_tok.pos}: cannot return a void expression")
            prev_t = self.func_return[0]
            unified = ret_t if prev_t is None else self.unify_return_types(prev_t, ret_t)
            self.func_return = (unified,)
        return ('ReturnStmt', val)

    def parse_print(self):
        p_tok = self.match('Print')
        if p_tok is None:
            p_tok = self.expect('Identifier')
            assert p_tok.val == 'print'
        self.expect('OpenParen')
        e = self.parse_logic_expr()
        self.expect('CloseParen')
        self.expect_semicolon_for(p_tok)
        self.eval_expr(e)
        return ('PrintStmt', e)

    def parse_assign(self):
        v, base_tok = self.parse_var()
        op = None
        for cand in ['Assign', 'PlusAssign', 'MinusAssign', 'MultAssign', 'DivAssign']:
            if self.match(cand):
                op = cand
                break
        if not op:
            raise SyntaxError(f"Expected assign op, got {self.current()}")
        e = self.parse_logic_expr()
        self.check_assign(base_tok, v, op, e)
        return ('Assign', v, op, e)

    def var_has_range_slice(self, v):
        if v[0] == 'SimpleVar':
            return False
        _, inner, slices = v
        return any(s[0] == 'SliceFromTo' for s in slices) or self.var_has_range_slice(inner)

    def check_assign(self, base_tok, v, op, rhs):
        if op == 'DivAssign' and self.is_zero_expr(rhs):
            raise SemanticError("division/modulo by zero")
        rhs_type = self.eval_expr(rhs)
        if rhs_type == 'TVoid':
            raise SemanticError("cannot assign void expression")
        if op == 'Assign':
            if rhs[0] == 'IntLit':
                val_tok = Token(base_tok.pos, 'IntLiteral', rhs[1])
            elif rhs[0] == 'FloatLit':
                val_tok = Token(base_tok.pos, 'FloatLiteral', rhs[1])
            elif rhs[0] == 'StringLit':
                val_tok = Token(base_tok.pos, 'StringLiteral', rhs[1])
            elif rhs[0] == 'BoolLit':
                val_tok = Token(base_tok.pos, 'BoolLiteral', rhs[1])
            else:
                val_tok = Token(base_tok.pos, op)
        else:
            val_tok = Token(base_tok.pos, op)
        if v[0] == 'IndexVar':
            if self.var_has_range_slice(v):
                raise SemanticError("slice assignment with ':' is not supported")
            key, _ = self.check_var_chain(v)
            base_t = self.var_types.get(key, 'TDynamic')
            if self.is_const_key(key):
                raise SemanticError(f"cannot mutate constant '{base_tok.val}'")
            if base_t == 'TString':
                raise SemanticError(f"strings are immutable and cannot be assigned by index ('{base_tok.val}')")
            if op != 'Assign':
                self.check_compound_compat(op, 'TDynamic', rhs_type)
            return
        found = self.symtable_lookup_scoped(base_tok.val)
        if found:
            key, (_, existing_val_tok, is_const) = found
            if is_const:
                if existing_val_tok.cls == 'Def':
                    raise SemanticError(f"cannot assign to function '{base_tok.val}'")
                if existing_val_tok.cls == 'Model':
                    raise SemanticError(f"cannot assign to model '{base_tok.val}'")
                raise SemanticError(f"cannot assign to constant '{base_tok.val}'")
            cur_type = self.var_types.get(key, 'TDynamic')
            if op == 'Assign':
                new_type = rhs_type
            else:
                self.check_compound_compat(op, cur_type, rhs_type)
                new_type = self.combine_compound_type(op, cur_type, rhs_type)
            self.symtable_update_scoped(key, base_tok, val_tok, new_type)
        else:
            if op != 'Assign':
                raise SemanticError(f"undeclared variable '{base_tok.val}' in compound assignment")
            self.symtable_insert_scoped(base_tok, val_tok, typ=rhs_type, is_const=False)

    def check_compound_compat(self, op, lt, rt):
        bin_map = {'PlusAssign': 'OpAdd', 'MinusAssign': 'OpSub', 'MultAssign': 'OpMul', 'DivAssign': 'OpDiv'}
        self.eval_binary_type(bin_map[op], lt, rt)

    def combine_compound_type(self, op, lt, rt):
        if op == 'PlusAssign':
            if lt == 'TInt' and rt == 'TInt': return 'TInt'
            if (lt == 'TFloat' or rt == 'TFloat') and self.is_numeric(lt) and self.is_numeric(rt): return 'TFloat'
            if lt == 'TString' and rt == 'TString': return 'TString'
            if self.is_list(lt) and self.is_list(rt): return ('TList', 'ShapeUnknown')
        if op == 'DivAssign' and lt == 'TInt' and rt == 'TInt': return 'TInt'
        if lt == 'TFloat' or rt == 'TFloat': return 'TFloat'
        if lt == 'TInt' and rt == 'TInt': return 'TInt'
        return 'TDynamic'

    def lookup_func_sig(self, fn_name):
        for scope in self.scope_stack:
            key = f"{scope}#{fn_name}"
            if key in self.func_sigs:
                return self.func_sigs[key]
        return self.func_sigs.get(fn_name)

    def check_func_call(self, fn_name, args):
        sig = self.lookup_func_sig(fn_name)
        if not sig:
            raise SemanticError(f"undeclared function '{fn_name}'")
        (min_a, max_a), ret_t = sig
        if len(args) < min_a or (max_a is not None and len(args) > max_a):
            raise SemanticError(f"function '{fn_name}' arity mismatch: expected ({min_a}, {max_a}), got {len(args)}")
        arg_types = [self.eval_expr(a) for a in args]
        return self.check_builtin_args(fn_name, args, arg_types, ret_t)

    def extract_pos_lit_int(self, expr_node):
        if expr_node[0] == 'IntLit':
            if expr_node[1] <= 0:
                raise SemanticError(f"matrix dimension must be positive, got {expr_node[1]}")
            return expr_node[1]
        if expr_node[0] == 'UnaryOp' and expr_node[1] == 'OpNeg' and expr_node[2][0] == 'IntLit':
            val = -expr_node[2][1]
            if val <= 0:
                raise SemanticError(f"matrix dimension must be positive, got {val}")
            return val
        return None

    def check_builtin_args(self, fn, args, arg_types, ret_t):
        if fn == "len":
            if not self.is_iterable(arg_types[0]):
                raise SemanticError(f"'len' requires iterable argument, got {arg_types[0]}")
            return ret_t
        if fn == "split":
            s_t, sep_t = arg_types
            if s_t not in ('TString', 'TDynamic') or sep_t not in ('TString', 'TDynamic'):
                raise SemanticError(f"'split' requires (string, string), got ({s_t}, {sep_t})")
            return ret_t
        if fn == "input" and len(arg_types) == 1:
            if arg_types[0] not in ('TString', 'TDynamic'):
                raise SemanticError(f"'input' prompt must be string, got {arg_types[0]}")
            return ret_t
        if fn in ("zeros", "ones"):
            for t in arg_types:
                if t not in ('TInt', 'TDynamic'):
                    raise SemanticError(f"matrix dimension must be int, got {t}")
            dims = [self.extract_pos_lit_int(a) for a in args]
            if all(d is not None for d in dims):
                return ('TList', ('ShapeKnown', dims))
            return ('TList', 'ShapeUnknown')
        if fn == "reshape":
            m_t, sh_t = arg_types
            if m_t == ('TList', 'ShapeIrregular'):
                raise SemanticError("cannot reshape irregular matrix")
            if not (self.is_list(m_t) or m_t == 'TDynamic'):
                raise SemanticError(f"'reshape' first argument must be list/matrix, got {m_t}")
            if sh_t == ('TList', 'ShapeIrregular') or not (self.is_list(sh_t) or sh_t == 'TDynamic'):
                raise SemanticError(f"'reshape' shape argument must be list, got {sh_t}")
            shape_expr = args[1]
            if shape_expr[0] == 'ListLit':
                for el in shape_expr[1]:
                    et = self.eval_expr(el)
                    if et not in ('TInt', 'TDynamic'):
                        raise SemanticError(f"matrix dimension must be int, got {et}")
                new_dims = [self.extract_pos_lit_int(el) for el in shape_expr[1]]
                if all(d is not None for d in new_dims):
                    if isinstance(m_t, tuple) and isinstance(m_t[1], tuple) and m_t[1][0] in ('ShapeKnown', 'ShapeNonNumeric'):
                        old_dims = m_t[1][1]
                        old_prod = 1
                        for d in old_dims: old_prod *= d
                        new_prod = 1
                        for d in new_dims: new_prod *= d
                        if old_prod != new_prod:
                            raise SemanticError(f"cannot reshape matrix of size {old_prod} into shape {new_dims}")
                        return ('TList', (m_t[1][0], new_dims))
                    return ('TList', ('ShapeKnown', new_dims))
            return ('TList', 'ShapeUnknown')
        if fn == "dot":
            self.check_numeric_matrix_expr(args[0])
            self.check_numeric_matrix_expr(args[1])
            return self.eval_matmul("dot", arg_types[0], arg_types[1])
        if fn in ("to_int", "int", "to_float", "float"):
            t = arg_types[0]
            if t not in ('TInt', 'TFloat', 'TBool', 'TString', 'TDynamic'):
                raise SemanticError(f"cannot convert {t} to number in '{fn}'")
            return 'TInt' if fn in ('to_int', 'int') else 'TFloat'
        return ret_t

    def check_var_chain(self, v):
        if v[0] == 'SimpleVar':
            name = v[1]
            found = self.symtable_lookup_scoped(name)
            if not found:
                raise SemanticError(f"undeclared variable '{name}'")
            key, _ = found
            return (key, self.var_types.get(key, 'TDynamic'))
        _, inner, slices = v
        key, inner_t = self.check_var_chain(inner)
        if not self.is_indexable(inner_t):
            raise SemanticError(f"type {inner_t} is not indexable")
        if inner_t == 'TString' and len(slices) > 1:
            raise SemanticError("too many indices for string")
        if inner_t == 'TDict' and len(slices) > 1:
            raise SemanticError("too many indices for dict")
        if isinstance(inner_t, tuple) and isinstance(inner_t[1], tuple) and inner_t[1][0] in ('ShapeKnown', 'ShapeNonNumeric'):
            dims = inner_t[1][1]
            if len(slices) > len(dims):
                raise SemanticError(f"too many indices for list/matrix: expected at most {len(dims)}, got {len(slices)}")
        for s in slices:
            if s[0] == 'SliceSingle':
                idx_t = self.eval_expr(s[1])
                if inner_t == 'TDict':
                    if idx_t not in ('TString', 'TDynamic'):
                        raise SemanticError(f"dictionary key must be string, got {idx_t}")
                elif inner_t == 'TDynamic':
                    if idx_t not in ('TString', 'TInt', 'TDynamic'):
                        raise SemanticError(f"index on dynamic value must be string or int, got {idx_t}")
                elif idx_t not in ('TInt', 'TDynamic'):
                    raise SemanticError(f"index must be int, got {idx_t}")
            else:
                if inner_t == 'TDict':
                    raise SemanticError("slicing with ':' not supported on dict")
                for bound in (s[1], s[2]):
                    if bound is not None:
                        bt = self.eval_expr(bound)
                        if bt not in ('TInt', 'TDynamic'):
                            raise SemanticError(f"slice bound must be int, got {bt}")
        if inner_t == 'TString':
            return (key, 'TString')
        if isinstance(inner_t, tuple) and isinstance(inner_t[1], tuple) and inner_t[1][0] in ('ShapeKnown', 'ShapeNonNumeric'):
            if any(s[0] == 'SliceFromTo' for s in slices):
                return (key, ('TList', 'ShapeUnknown'))
            rem = inner_t[1][1][len(slices):]
            return (key, 'TDynamic' if not rem else ('TList', (inner_t[1][0], rem)))
        return (key, 'TDynamic')

    def is_numeric(self, t):
        return t in ('TInt', 'TFloat', 'TDynamic')

    def is_list(self, t):
        return isinstance(t, tuple) and t[0] == 'TList'

    def is_indexable(self, t):
        return self.is_list(t) or t in ('TString', 'TDict', 'TDynamic')

    def is_iterable(self, t):
        return self.is_list(t) or t in ('TString', 'TDict', 'TDynamic')

    def check_bool_condition(self, ctx, t):
        if t not in ('TBool', 'TDynamic'):
            raise SemanticError(f"condition in '{ctx}' must be boolean, got {t}")

    def infer_list_type(self, elems):
        if not elems:
            return ('TList', ('ShapeKnown', [0]))
        elem_types = [self.eval_expr(el) for el in elems]
        if ('TList', 'ShapeIrregular') in elem_types:
            return ('TList', 'ShapeIrregular')
        if all(isinstance(t, tuple) and isinstance(t[1], tuple) and t[1][0] in ('ShapeKnown', 'ShapeNonNumeric') for t in elem_types):
            dims = [t[1][1] for t in elem_types]
            if all(d == dims[0] for d in dims[1:]):
                non_num = any(t[1][0] == 'ShapeNonNumeric' for t in elem_types)
                ctor = 'ShapeNonNumeric' if non_num else 'ShapeKnown'
                return ('TList', (ctor, [len(elems)] + dims[0]))
            return ('TList', 'ShapeIrregular')
        if any(self.is_list(t) for t in elem_types):
            if all(self.is_list(t) or t == 'TDynamic' for t in elem_types):
                return ('TList', 'ShapeUnknown')
            return ('TList', 'ShapeIrregular')
        if any(t not in ('TInt', 'TFloat', 'TDynamic') for t in elem_types):
            return ('TList', ('ShapeNonNumeric', [len(elems)]))
        if 'TDynamic' in elem_types:
            return ('TList', 'ShapeUnknown')
        return ('TList', ('ShapeKnown', [len(elems)]))

    def check_numeric_matrix_expr(self, expr_node):
        if expr_node[0] == 'ListLit':
            for el in expr_node[1]:
                if el[0] == 'ListLit':
                    self.check_numeric_matrix_expr(el)
                else:
                    t = self.eval_expr(el)
                    if not (self.is_numeric(t) or self.is_list(t)):
                        raise SemanticError(f"matrix elements must be numeric, got {t}")

    def eval_mat_add(self, lt, rt):
        if lt == ('TList', 'ShapeIrregular') or rt == ('TList', 'ShapeIrregular'):
            raise SemanticError("operator '++' cannot be applied to irregular matrix")
        if (isinstance(lt, tuple) and isinstance(lt[1], tuple) and lt[1][0] == 'ShapeNonNumeric') or \
           (isinstance(rt, tuple) and isinstance(rt[1], tuple) and rt[1][0] == 'ShapeNonNumeric'):
            raise SemanticError("matrix elements must be numeric for '++'")
        if not ((self.is_list(lt) or lt == 'TDynamic') and (self.is_list(rt) or rt == 'TDynamic')):
            raise SemanticError(f"operator '++' requires matrix/list operands, got {lt} and {rt}")
        if isinstance(lt, tuple) and isinstance(lt[1], tuple) and lt[1][0] == 'ShapeKnown' and \
           isinstance(rt, tuple) and isinstance(rt[1], tuple) and rt[1][0] == 'ShapeKnown':
            s1, s2 = lt[1][1], rt[1][1]
            if s1 != s2:
                raise SemanticError(f"matrix dimension mismatch in '++': {s1} vs {s2}")
            return ('TList', ('ShapeKnown', s1))
        return ('TList', 'ShapeUnknown')

    def eval_matmul(self, op_name, lt, rt):
        if lt == ('TList', 'ShapeIrregular') or rt == ('TList', 'ShapeIrregular'):
            raise SemanticError(f"operator '{op_name}' cannot be applied to irregular matrix")
        if (isinstance(lt, tuple) and isinstance(lt[1], tuple) and lt[1][0] == 'ShapeNonNumeric') or \
           (isinstance(rt, tuple) and isinstance(rt[1], tuple) and rt[1][0] == 'ShapeNonNumeric'):
            raise SemanticError(f"matrix elements must be numeric for '{op_name}'")
        if not ((self.is_list(lt) or lt == 'TDynamic') and (self.is_list(rt) or rt == 'TDynamic')):
            raise SemanticError(f"operator '{op_name}' requires matrix/list operands, got {lt} and {rt}")
        if isinstance(lt, tuple) and isinstance(lt[1], tuple) and lt[1][0] == 'ShapeKnown' and \
           isinstance(rt, tuple) and isinstance(rt[1], tuple) and rt[1][0] == 'ShapeKnown':
            s1, s2 = lt[1][1], rt[1][1]
            if not s1 or not s2 or any(d == 0 for d in s1) or any(d == 0 for d in s2):
                raise SemanticError(f"cannot multiply empty matrix in '{op_name}'")
            if len(s1) == 2 and len(s2) == 2:
                m, n = s1; p, q = s2
                if n != p:
                    raise SemanticError(f"matrix dimension mismatch in '{op_name}': cannot multiply ({m}x{n}) by ({p}x{q})")
                return ('TList', ('ShapeKnown', [m, q]))
            if len(s1) == 2 and len(s2) == 1:
                m, n = s1; p = s2[0]
                if n != p:
                    raise SemanticError(f"matrix dimension mismatch in '{op_name}': ({m}x{n}) vs vector({p})")
                return ('TList', ('ShapeKnown', [m]))
            if len(s1) == 1 and len(s2) == 2:
                n = s1[0]; p, q = s2
                if n != p:
                    raise SemanticError(f"matrix dimension mismatch in '{op_name}': vector({n}) vs ({p}x{q})")
                return ('TList', ('ShapeKnown', [q]))
            if len(s1) == 1 and len(s2) == 1:
                if s1[0] != s2[0]:
                    raise SemanticError(f"vector dimension mismatch in '{op_name}': {s1[0]} vs {s2[0]}")
                return 'TDynamic'
            inner_l = s1[-1]
            inner_r = s2[-2] if len(s2) >= 2 else s2[0]
            if inner_l != inner_r:
                raise SemanticError(f"tensor dimension mismatch in '{op_name}': {s1} vs {s2}")
            return ('TList', 'ShapeUnknown')
        return ('TList', 'ShapeUnknown')

    def is_zero_expr(self, expr_node):
        if expr_node[0] in ('IntLit', 'FloatLit') and expr_node[1] == 0:
            return True
        if expr_node[0] == 'UnaryOp' and expr_node[1] in ('OpNeg', 'OpPos'):
            return self.is_zero_expr(expr_node[2])
        if expr_node[0] == 'VarExpr' and expr_node[1][0] == 'SimpleVar':
            found = self.symtable_lookup_scoped(expr_node[1][1])
            if found and self.is_const_zero_key(found[0]):
                return True
        return False

    def is_neg_int_lit(self, expr_node):
        return expr_node[0] == 'UnaryOp' and expr_node[1] == 'OpNeg' and expr_node[2][0] == 'IntLit' and expr_node[2][1] > 0

    def eval_expr(self, e):
        kind = e[0]
        if kind == 'IntLit': return 'TInt'
        if kind == 'FloatLit': return 'TFloat'
        if kind == 'StringLit': return 'TString'
        if kind == 'BoolLit': return 'TBool'
        if kind == 'VarExpr':
            return self.check_var_chain(e[1])[1]
        if kind == 'FuncCallExpr':
            _, fc = e
            ret_t = self.check_func_call(fc[1], fc[2])
            if ret_t == 'TVoid':
                raise SemanticError(f"function '{fc[1]}' does not return a value and cannot be used in an expression")
            return ret_t
        if kind == 'ListLit':
            return self.infer_list_type(e[1])
        if kind == 'DictLit':
            for _, val in e[1]:
                self.eval_expr(val)
            return 'TDict'
        if kind == 'ListComp':
            _, val_expr, var_tok, src_expr, cond_expr = e
            src_t = self.eval_expr(src_expr)
            if not self.is_iterable(src_t):
                raise SemanticError(f"list comprehension source must be iterable, got {src_t}")
            self.enter_anon_scope('lc')
            in_tok = Token(var_tok.pos, 'In')
            self.symtable_insert_scoped(var_tok, in_tok, typ='TDynamic')
            self.eval_expr(val_expr)
            if cond_expr is not None:
                self.check_bool_condition('list comprehension', self.eval_expr(cond_expr))
            self.exit_scope()
            return ('TList', 'ShapeUnknown')
        if kind == 'UnaryOp':
            _, op, sub = e
            t = self.eval_expr(sub)
            if op == 'OpNot':
                if t not in ('TBool', 'TDynamic'):
                    raise SemanticError(f"'not' requires boolean operand, got {t}")
                return 'TBool'
            if not self.is_numeric(t):
                raise SemanticError(f"unary +/- requires numeric operand, got {t}")
            return t
        if kind == 'BinaryOp':
            _, op, left, right = e
            if op == 'OpMatMul':
                self.check_numeric_matrix_expr(left)
                self.check_numeric_matrix_expr(right)
                return self.eval_matmul("@", self.eval_expr(left), self.eval_expr(right))
            if op == 'OpMatAdd':
                self.check_numeric_matrix_expr(left)
                self.check_numeric_matrix_expr(right)
                return self.eval_mat_add(self.eval_expr(left), self.eval_expr(right))
            if op == 'OpPow':
                lt = self.eval_expr(left)
                rt = self.eval_expr(right)
                base_t = self.eval_binary_type(op, lt, rt)
                if base_t == 'TInt' and self.is_neg_int_lit(right):
                    return 'TFloat'
                return base_t
            if op in ('OpDiv', 'OpMod') and self.is_zero_expr(right):
                raise SemanticError("division/modulo by zero")
            lt = self.eval_expr(left)
            rt = self.eval_expr(right)
            return self.eval_binary_type(op, lt, rt)
        return 'TDynamic'

    def eval_binary_type(self, op, lt, rt):
        if op in ('OpOr', 'OpAnd'):
            if lt in ('TBool', 'TDynamic') and rt in ('TBool', 'TDynamic'):
                return 'TBool'
            raise SemanticError(f"logical '{op}' requires boolean operands, got {lt} and {rt}")
        if op == 'In':
            if rt == 'TString':
                if lt not in ('TString', 'TDynamic'):
                    raise SemanticError(f"left operand of 'in' on string must be string, got {lt}")
                return 'TBool'
            if rt == 'TDict':
                if lt not in ('TString', 'TDynamic'):
                    raise SemanticError(f"left operand of 'in' on dict must be string key, got {lt}")
                return 'TBool'
            if not self.is_iterable(rt):
                raise SemanticError(f"right operand of 'in' must be iterable, got {rt}")
            return 'TBool'
        if op in ('Equal', 'NotEqual'):
            if lt == 'TDynamic' or rt == 'TDynamic' or (self.is_numeric(lt) and self.is_numeric(rt)) or (self.is_list(lt) and self.is_list(rt)) or lt == rt:
                return 'TBool'
            raise SemanticError(f"cannot compare incompatible types {lt} and {rt}")
        if op in ('Less', 'LessEqual', 'Greater', 'GreaterEqual'):
            if lt == 'TDynamic' or rt == 'TDynamic' or (self.is_numeric(lt) and self.is_numeric(rt)) or (lt == rt == 'TString') or (self.is_list(lt) and self.is_list(rt)):
                return 'TBool'
            raise SemanticError(f"cannot order incompatible types {lt} and {rt}")
        if op == 'OpAdd':
            if lt == 'TDynamic' or rt == 'TDynamic':
                return ('TList', 'ShapeUnknown') if (self.is_list(lt) or self.is_list(rt)) else 'TDynamic'
            if lt == 'TInt' and rt == 'TInt': return 'TInt'
            if self.is_numeric(lt) and self.is_numeric(rt): return 'TFloat'
            if lt == 'TString' and rt == 'TString': return 'TString'
            if self.is_list(lt) and self.is_list(rt): return ('TList', 'ShapeUnknown')
            raise SemanticError(f"incompatible types for '+': {lt} and {rt}")
        if op == 'OpCat':
            if lt == 'TDynamic' or rt == 'TDynamic': return 'TDynamic'
            if lt == 'TString' and rt == 'TString': return 'TString'
            if self.is_list(lt) and self.is_list(rt): return ('TList', 'ShapeUnknown')
            raise SemanticError(f"incompatible types for 'cat': {lt} and {rt}")
        if op == 'OpMatMul':
            return self.eval_matmul("@", lt, rt)
        if op == 'OpMatAdd':
            return self.eval_mat_add(lt, rt)
        if op in ('OpSub', 'OpMul', 'OpDiv', 'OpMod', 'OpPow'):
            if self.is_numeric(lt) and self.is_numeric(rt):
                if lt == 'TDynamic' or rt == 'TDynamic': return 'TDynamic'
                return 'TFloat' if ('TFloat' in (lt, rt)) else 'TInt'
            raise SemanticError(f"arithmetic operator '{op}' requires numeric operands, got {lt} and {rt}")
        return 'TDynamic'

    def parse_var(self):
        name_tok = self.expect('Identifier')
        v = ('SimpleVar', name_tok.val)
        while self.match('OpenBracket'):
            slices = []
            slices.append(self.parse_slice())
            while self.match('Comma'):
                slices.append(self.parse_slice())
            self.expect('CloseBracket')
            v = ('IndexVar', v, slices)
        return (v, name_tok)

    def parse_slice(self):
        # <slice> → <expr> ":" <expr> | <expr> ":" | ":" <expr> | ":" | <expr>
        save = self.pos
        if self.match('Colon'):
            # ":" <expr> or ":"
            save2 = self.pos
            try:
                e = self.parse_expr()
                return ('SliceFromTo', None, e)
            except Exception:
                self.pos = save2
                return ('SliceFromTo', None, None)
        else:
            e1 = self.parse_expr()
            if self.match('Colon'):
                save2 = self.pos
                try:
                    e2 = self.parse_expr()
                    return ('SliceFromTo', e1, e2)
                except Exception:
                    self.pos = save2
                    return ('SliceFromTo', e1, None)
            else:
                return ('SliceSingle', e1)

    def parse_func_call(self):
        name_tok = self.expect('Identifier')
        self.expect('OpenParen')
        args = []
        if self.current() and self.current().cls != 'CloseParen':
            args.append(self.parse_logic_expr())
            while self.match('Comma'):
                args.append(self.parse_logic_expr())
        self.expect('CloseParen')
        return ('CallFunc', name_tok.val, args)

    # Expression parsing with precedence
    def parse_logic_expr(self):
        left = self.parse_logic_term()
        while self.match('Or'):
            right = self.parse_logic_term()
            left = ('BinaryOp', 'OpOr', left, right)
        return left

    def parse_logic_term(self):
        left = self.parse_rel_expr()
        while self.match('And'):
            right = self.parse_rel_expr()
            left = ('BinaryOp', 'OpAnd', left, right)
        return left

    def parse_rel_expr(self):
        if self.match('Not'):
            sub = self.parse_rel_expr()
            return ('UnaryOp', 'OpNot', sub)
        save = self.pos
        try:
            left = self.parse_expr()
            rel_ops = ['Equal', 'NotEqual', 'LessEqual', 'GreaterEqual', 'Less', 'Greater', 'In']
            op = None
            for ro in rel_ops:
                if self.match(ro):
                    op = ro
                    break
            if op:
                right = self.parse_expr()
                return ('BinaryOp', op, left, right)
            self.pos = save
        except Exception:
            self.pos = save
        return self.parse_expr()

    def parse_expr(self):
        left = self.parse_term()
        while True:
            if self.match('Plus'):
                r = self.parse_term()
                left = ('BinaryOp', 'OpAdd', left, r)
            elif self.match('Minus'):
                r = self.parse_term()
                left = ('BinaryOp', 'OpSub', left, r)
            elif self.match('Cat'):
                r = self.parse_term()
                left = ('BinaryOp', 'OpCat', left, r)
            elif self.match('MatrixAdd'):
                r = self.parse_term()
                left = ('BinaryOp', 'OpMatAdd', left, r)
            else:
                break
        return left

    def parse_term(self):
        left = self.parse_factor()
        while True:
            if self.match('Multiply'):
                r = self.parse_factor()
                left = ('BinaryOp', 'OpMul', left, r)
            elif self.match('Divide'):
                r = self.parse_factor()
                left = ('BinaryOp', 'OpDiv', left, r)
            elif self.match('Modulo'):
                r = self.parse_factor()
                left = ('BinaryOp', 'OpMod', left, r)
            elif self.match('MatrixMult'):
                r = self.parse_factor()
                left = ('BinaryOp', 'OpMatMul', left, r)
            else:
                break
        return left

    def parse_factor(self):
        u = self.parse_unary()
        if self.match('Power') or self.match('Caret'):
            r = self.parse_factor()
            return ('BinaryOp', 'OpPow', u, r)
        return u

    def parse_unary(self):
        if self.match('Minus'):
            return ('UnaryOp', 'OpNeg', self.parse_unary())
        if self.match('Plus'):
            return ('UnaryOp', 'OpPos', self.parse_unary())
        return self.parse_primary()

    def parse_primary(self):
        tok = self.current()
        if not tok:
            raise SyntaxError("Unexpected EOF in expr")

        if tok.cls == 'IntLiteral':
            self.pos += 1
            return ('IntLit', tok.val)
        if tok.cls == 'FloatLiteral':
            self.pos += 1
            return ('FloatLit', tok.val)
        if tok.cls == 'StringLiteral':
            self.pos += 1
            return ('StringLit', tok.val)
        if tok.cls == 'BoolLiteral':
            self.pos += 1
            return ('BoolLit', tok.val)

        if tok.cls == 'OpenParen':
            self.pos += 1
            e = self.parse_logic_expr()
            self.expect('CloseParen')
            return e

        if tok.cls == 'OpenBracket':
            self.pos += 1
            if self.match('CloseBracket'):
                return ('ListLit', [])
            # Could be list comprehension or list literal
            save = self.pos
            try:
                first = self.parse_logic_expr()
                if self.match('For'):
                    var_tok = self.expect('Identifier')
                    self.expect('In')
                    src = self.parse_expr()
                    cond = None
                    if self.match('If'):
                        cond = self.parse_logic_expr()
                    self.expect('CloseBracket')
                    return ('ListComp', first, var_tok, src, cond)
            except Exception:
                pass
            self.pos = save
            elems = [self.parse_logic_expr()]
            while self.match('Comma'):
                elems.append(self.parse_logic_expr())
            self.expect('CloseBracket')
            return ('ListLit', elems)

        if tok.cls == 'OpenBrace':
            self.pos += 1
            pairs = []
            if not self.match('CloseBrace'):
                k = self.expect('StringLiteral').val
                self.expect('Colon')
                v = self.parse_logic_expr()
                pairs.append((k, v))
                while self.match('Comma'):
                    k = self.expect('StringLiteral').val
                    self.expect('Colon')
                    v = self.parse_logic_expr()
                    pairs.append((k, v))
                self.expect('CloseBrace')
            return ('DictLit', pairs)

        if tok.cls == 'Identifier':
            # func_call or var
            save = self.pos
            try:
                fc = self.parse_func_call()
                return ('FuncCallExpr', fc)
            except Exception:
                self.pos = save
                v, _ = self.parse_var()
                return ('VarExpr', v)

        raise SyntaxError(f"Unexpected token in primary: {tok}")

# ==================== RUNTIME EVALUATOR MIRRORING Parser/Evaluator.hs ====================
class _ReturnSignal(Exception):
    def __init__(self, value):
        self.value = value

class Evaluator:
    def __init__(self, inputs=None):
        self.inputs = list(inputs or [])
        self.outputs = []

    def coerce_int_to_float(self, n):
        return float(n)

    def check_int_range(self, ctx, n):
        if n < INT64_MIN or n > INT64_MAX:
            raise RuntimeEvalError(f"numeric limit exceeded in {ctx}: integer value out of 64-bit signed range")
        return n

    def check_float_finite(self, ctx, d):
        if math.isinf(d):
            raise RuntimeEvalError(f"numeric limit exceeded in {ctx}: floating-point value out of range")
        if math.isnan(d):
            raise RuntimeEvalError(f"invalid floating-point result (NaN) in {ctx}")
        return d

    def render(self, v):
        if v is None:
            return "void"
        if isinstance(v, bool):
            return "true" if v else "false"
        if isinstance(v, (int, float)):
            return str(v)
        if isinstance(v, str):
            return v
        if isinstance(v, list):
            return "[" + ", ".join(self.render(x) for x in v) + "]"
        if isinstance(v, dict):
            return "{" + ", ".join(f'"{k}": {self.render(val)}' for k, val in v.items()) + "}"
        return str(v)

    def execute_program(self, stmts):
        frames = [{}]  # each frame: {name: ('var', val, is_const) | ('func', params, body, closure_frames)}
        self.exec_stmts(frames, stmts)
        return self.outputs

    def lookup(self, frames, name):
        for frame in frames:
            if name in frame:
                return frame, frame[name]
        return None, None

    def exec_stmts(self, frames, stmts):
        for s in stmts:
            self.exec_stmt(frames, s)

    def exec_stmt(self, frames, s):
        kind = s[0]
        if kind == 'FuncDef':
            _, name, params, body = s
            frames[0][name] = ('func', params, body, list(frames))
        elif kind == 'ModelDef':
            _, name, body = s
            mframes = [{}] + frames
            self.exec_stmts(mframes, body)
            frames[0][name] = ('var', name, True)
        elif kind == 'EnumDef':
            _, name, members = s
            frames[0][name] = ('var', name, True)
            for idx, m in enumerate(members):
                frames[0][m] = ('var', idx, True)
        elif kind == 'ConstDecl':
            _, name, expr_node = s
            val = self.eval_expr(frames, expr_node)
            frames[0][name] = ('var', val, True)
        elif kind == 'AssignStmt':
            self.exec_assign(frames, s[1])
        elif kind == 'FuncCallStmt':
            self.eval_func_call(frames, s[1])
        elif kind == 'PrintStmt':
            val = self.eval_expr(frames, s[1])
            self.outputs.append(self.render(val))
        elif kind == 'ReturnStmt':
            val = None if s[1] is None else self.eval_expr(frames, s[1])
            raise _ReturnSignal(val)
        elif kind == 'IfStmt':
            _, cond, then_b, else_b = s
            cval = self.eval_expr(frames, cond)
            if not isinstance(cval, bool):
                raise RuntimeEvalError(f"if condition must be bool, got {type(cval).__name__}")
            if cval:
                self.exec_stmts([{}] + frames, then_b)
            elif else_b is not None:
                self.exec_stmts([{}] + frames, else_b)
        elif kind == 'WhileStmt':
            _, cond, body = s
            while True:
                cval = self.eval_expr(frames, cond)
                if not isinstance(cval, bool):
                    raise RuntimeEvalError(f"while condition must be bool, got {type(cval).__name__}")
                if not cval:
                    break
                self.exec_stmts([{}] + frames, body)
        elif kind == 'ForStmt':
            _, init_a, cond, step_a, body = s
            fframes = [{}] + frames
            self.exec_assign(fframes, init_a)
            while True:
                cval = self.eval_expr(fframes, cond)
                if not isinstance(cval, bool):
                    raise RuntimeEvalError(f"for condition must be bool, got {type(cval).__name__}")
                if not cval:
                    break
                self.exec_stmts(fframes, body)
                self.exec_assign(fframes, step_a)
        elif kind == 'ForInStmt':
            _, var_name, src_expr, body = s
            src_val = self.eval_expr(frames, src_expr)
            items = list(src_val.keys()) if isinstance(src_val, dict) else list(src_val)
            for item in items:
                iframes = [{}] + frames
                iframes[0][var_name] = ('var', item, False)
                self.exec_stmts(iframes, body)
        else:
            raise RuntimeEvalError(f"Unsupported statement: {kind}")

    def root_var_name(self, v):
        return v[1] if v[0] == 'SimpleVar' else self.root_var_name(v[1])

    def exec_assign(self, frames, assign_node):
        _, var, op, expr_node = assign_node
        rhs = self.eval_expr(frames, expr_node)
        if var[0] == 'SimpleVar':
            name = var[1]
            frame, binding = self.lookup(frames, name)
            if binding is None:
                if op != 'Assign':
                    raise RuntimeEvalError(f"undeclared variable '{name}' in compound assignment")
                frames[0][name] = ('var', rhs, False)
            else:
                if binding[0] == 'func':
                    raise RuntimeEvalError(f"cannot assign to function '{name}'")
                if binding[2]:
                    raise RuntimeEvalError(f"cannot assign to constant '{name}'")
                new_val = self.apply_assign_op(op, binding[1], rhs)
                frame[name] = ('var', new_val, False)
        else:
            root = self.root_var_name(var)
            _, rbind = self.lookup(frames, root)
            if rbind and rbind[0] == 'var' and rbind[2]:
                raise RuntimeEvalError(f"cannot mutate constant '{root}'")
            container = self.eval_var(frames, var[1])
            slices = var[2]
            for s in slices[:-1]:
                if s[0] != 'SliceSingle':
                    raise RuntimeEvalError("slice assignment not supported")
                container = self.apply_single_index(frames, container, s[1])
            last_s = slices[-1]
            if last_s[0] != 'SliceSingle':
                raise RuntimeEvalError("slice assignment not supported")
            idx = self.eval_expr(frames, last_s[1])
            if isinstance(container, list):
                if isinstance(idx, bool) or not isinstance(idx, int):
                    raise RuntimeEvalError("list index must be int")
                ridx = len(container) + idx if idx < 0 else idx
                if ridx < 0 or ridx >= len(container):
                    raise RuntimeEvalError(f"index {idx} out of bounds for length {len(container)}")
                container[ridx] = self.apply_assign_op(op, container[ridx], rhs)
            elif isinstance(container, dict):
                if not isinstance(idx, str):
                    raise RuntimeEvalError("dict key must be string")
                if op == 'Assign':
                    container[idx] = rhs
                else:
                    if idx not in container:
                        raise RuntimeEvalError(f"key {idx!r} not found in dict")
                    container[idx] = self.apply_assign_op(op, container[idx], rhs)
            elif isinstance(container, str):
                raise RuntimeEvalError("strings are immutable and cannot be assigned by index")
            else:
                raise RuntimeEvalError("target is not indexable for assignment")

    def apply_assign_op(self, op, lhs, rhs):
        if op == 'Assign': return rhs
        op_map = {'PlusAssign': 'OpAdd', 'MinusAssign': 'OpSub', 'MultAssign': 'OpMul', 'DivAssign': 'OpDiv'}
        return self.eval_bin_val(op_map[op], lhs, rhs)

    def eval_var(self, frames, v):
        if v[0] == 'SimpleVar':
            _, binding = self.lookup(frames, v[1])
            if binding is None:
                raise RuntimeEvalError(f"runtime variable '{v[1]}' has no value")
            if binding[0] == 'func':
                raise RuntimeEvalError(f"'{v[1]}' is a function, not a variable")
            return binding[1]
        container = self.eval_var(frames, v[1])
        for s in v[2]:
            if s[0] == 'SliceSingle':
                container = self.apply_single_index(frames, container, s[1])
            else:
                lo = None if s[1] is None else self.eval_expr(frames, s[1])
                hi = None if s[2] is None else self.eval_expr(frames, s[2])
                if not isinstance(container, (list, str)):
                    raise RuntimeEvalError("slicing not supported on this type")
                container = container[lo:hi]
        return container

    def apply_single_index(self, frames, container, idx_expr):
        idx = self.eval_expr(frames, idx_expr)
        if isinstance(container, (list, str)):
            if isinstance(idx, bool) or not isinstance(idx, int):
                raise RuntimeEvalError("index must be int")
            ridx = len(container) + idx if idx < 0 else idx
            if ridx < 0 or ridx >= len(container):
                raise RuntimeEvalError(f"index {idx} out of bounds for length {len(container)}")
            return container[ridx]
        if isinstance(container, dict):
            if not isinstance(idx, str):
                raise RuntimeEvalError("dict key must be string")
            if idx not in container:
                raise RuntimeEvalError(f"key {idx!r} not found in dict")
            return container[idx]
        raise RuntimeEvalError("value is not indexable")

    def is_num(self, v):
        return not isinstance(v, bool) and isinstance(v, (int, float))

    def eval_expr(self, frames, e):
        kind = e[0]
        if kind in ('IntLit', 'FloatLit', 'StringLit', 'BoolLit'):
            return e[1]
        if kind == 'LitExpr':
            return e[1][1]
        if kind == 'VarExpr':
            return self.eval_var(frames, e[1])
        if kind == 'FuncCallExpr':
            return self.eval_func_call(frames, e[1])
        if kind == 'ListLit':
            return [self.eval_expr(frames, el) for el in e[1]]
        if kind == 'DictLit':
            return {k: self.eval_expr(frames, val) for k, val in e[1]}
        if kind == 'ListComp':
            _, val_expr, var_tok, src_expr, cond_expr = e
            var_name = var_tok.val
            src_val = self.eval_expr(frames, src_expr)
            items = list(src_val.keys()) if isinstance(src_val, dict) else list(src_val)
            out = []
            for item in items:
                lc_frames = [{var_name: ('var', item, False)}] + frames
                if cond_expr is None or self.eval_expr(lc_frames, cond_expr):
                    out.append(self.eval_expr(lc_frames, val_expr))
            return out
        if kind == 'UnaryOp':
            _, op, sub = e
            v = self.eval_expr(frames, sub)
            if op == 'OpNot':
                if not isinstance(v, bool):
                    raise RuntimeEvalError("'not' requires bool")
                return not v
            if not self.is_num(v):
                raise RuntimeEvalError("unary +/- requires numeric operand")
            if op == 'OpNeg':
                if isinstance(v, int):
                    return self.check_int_range("unary '-'", -v)
                return self.check_float_finite("unary '-'", -v)
            return +v
        if kind == 'BinaryOp':
            _, op, left, right = e
            if op == 'OpAnd':
                lv = self.eval_expr(frames, left)
                if not isinstance(lv, bool):
                    raise RuntimeEvalError("logical 'and' requires bool")
                if not lv:
                    return False
                rv = self.eval_expr(frames, right)
                if not isinstance(rv, bool):
                    raise RuntimeEvalError("logical 'and' requires bool")
                return rv
            if op == 'OpOr':
                lv = self.eval_expr(frames, left)
                if not isinstance(lv, bool):
                    raise RuntimeEvalError("logical 'or' requires bool")
                if lv:
                    return True
                rv = self.eval_expr(frames, right)
                if not isinstance(rv, bool):
                    raise RuntimeEvalError("logical 'or' requires bool")
                return rv
            lv = self.eval_expr(frames, left)
            rv = self.eval_expr(frames, right)
            return self.eval_bin_val(op, lv, rv)
        raise RuntimeEvalError(f"Unsupported expr: {kind}")

    def eval_bin_val(self, op, a, b):
        if op == 'OpAdd':
            if isinstance(a, int) and not isinstance(a, bool) and isinstance(b, int) and not isinstance(b, bool):
                return self.check_int_range("'+'", a + b)
            if self.is_num(a) and self.is_num(b):
                return self.check_float_finite("'+'", self.coerce_int_to_float(a) + self.coerce_int_to_float(b))
            if isinstance(a, str) and isinstance(b, str):
                return a + b
            if isinstance(a, list) and isinstance(b, list):
                return a + b
            raise RuntimeEvalError("incompatible types for '+'")
        if op == 'OpCat':
            if (isinstance(a, str) and isinstance(b, str)) or (isinstance(a, list) and isinstance(b, list)):
                return a + b
            raise RuntimeEvalError("incompatible types for 'cat'")
        if op == 'OpSub':
            if isinstance(a, int) and not isinstance(a, bool) and isinstance(b, int) and not isinstance(b, bool):
                return self.check_int_range("'-'", a - b)
            return self.check_float_finite("'-'", self.coerce_int_to_float(a) - self.coerce_int_to_float(b))
        if op == 'OpMul':
            if isinstance(a, int) and not isinstance(a, bool) and isinstance(b, int) and not isinstance(b, bool):
                return self.check_int_range("'*'", a * b)
            return self.check_float_finite("'*'", self.coerce_int_to_float(a) * self.coerce_int_to_float(b))
        if op == 'OpDiv':
            if b == 0:
                raise RuntimeEvalError("division by zero")
            if isinstance(a, int) and not isinstance(a, bool) and isinstance(b, int) and not isinstance(b, bool):
                return self.check_int_range("'/'", a // b)
            return self.check_float_finite("'/'", self.coerce_int_to_float(a) / self.coerce_int_to_float(b))
        if op == 'OpMod':
            if b == 0:
                raise RuntimeEvalError("modulo by zero")
            if isinstance(a, int) and not isinstance(a, bool) and isinstance(b, int) and not isinstance(b, bool):
                return self.check_int_range("'%'", a % b)
            return self.check_float_finite("'%'", self.coerce_int_to_float(a) % self.coerce_int_to_float(b))
        if op == 'OpPow':
            if isinstance(a, int) and not isinstance(a, bool) and isinstance(b, int) and not isinstance(b, bool):
                if b < 0:
                    try:
                        return self.check_float_finite("'**'", self.coerce_int_to_float(a) ** self.coerce_int_to_float(b))
                    except OverflowError:
                        raise RuntimeEvalError("numeric limit exceeded in '**': floating-point value out of range")
                if b == 0:
                    return 1
                if a == 0:
                    return 0
                if a == 1:
                    return 1
                if a == -1:
                    return 1 if b % 2 == 0 else -1
                if b >= 64:
                    raise RuntimeEvalError("numeric limit exceeded in '**': integer value out of 64-bit signed range")
                return self.check_int_range("'**'", a ** b)
            try:
                return self.check_float_finite("'**'", self.coerce_int_to_float(a) ** self.coerce_int_to_float(b))
            except OverflowError:
                raise RuntimeEvalError("numeric limit exceeded in '**': floating-point value out of range")
        if op == 'Equal':
            return self.values_equal(a, b)
        if op == 'NotEqual':
            return not self.values_equal(a, b)
        if op in ('Less', 'LessEqual', 'Greater', 'GreaterEqual'):
            if self.is_num(a) and self.is_num(b):
                fa, fb = self.coerce_int_to_float(a), self.coerce_int_to_float(b)
            else:
                fa, fb = a, b
            if op == 'Less': return fa < fb
            if op == 'LessEqual': return fa <= fb
            if op == 'Greater': return fa > fb
            if op == 'GreaterEqual': return fa >= fb
        if op == 'In':
            if isinstance(b, str):
                return a in b
            if isinstance(b, dict):
                return a in b
            if isinstance(b, list):
                return any(self.values_equal(a, x) for x in b)
            raise RuntimeEvalError("right operand of 'in' must be iterable")
        if op == 'OpMatMul':
            return self.eval_matmul(a, b)
        if op == 'OpMatAdd':
            return self.eval_mat_add(a, b)
        raise RuntimeEvalError(f"Unsupported binop: {op}")

    def _validate_mat_add_shape(self, v):
        if not isinstance(v, list):
            raise RuntimeEvalError("operator '++' requires list/matrix operands")
        if not v:
            return [0]
        if all(isinstance(el, list) for el in v):
            sub_shapes = [self._validate_mat_add_shape(el) for el in v]
            if not all(s == sub_shapes[0] for s in sub_shapes[1:]):
                raise RuntimeEvalError("operator '++' cannot be applied to irregular matrix")
            return [len(v)] + sub_shapes[0]
        if any(isinstance(el, list) for el in v):
            raise RuntimeEvalError("operator '++' cannot be applied to irregular matrix")
        if not all(self.is_num(el) for el in v):
            raise RuntimeEvalError("matrix elements must be numeric for '++'")
        return [len(v)]

    def eval_mat_add(self, a, b):
        s1 = self._validate_mat_add_shape(a)
        s2 = self._validate_mat_add_shape(b)
        if s1 != s2:
            raise RuntimeEvalError(f"matrix dimension mismatch in '++': {s1} vs {s2}")
        return self._eval_mat_add_elem(a, b)

    def _eval_mat_add_elem(self, a, b):
        if isinstance(a, list) and isinstance(b, list):
            if len(a) != len(b):
                raise RuntimeEvalError(f"matrix/list dimension mismatch in '++': {len(a)} vs {len(b)}")
            return [self._eval_mat_add_elem(x, y) for x, y in zip(a, b)]
        if isinstance(a, int) and not isinstance(a, bool) and isinstance(b, int) and not isinstance(b, bool):
            return self.check_int_range("'++'", a + b)
        if self.is_num(a) and self.is_num(b):
            return self.check_float_finite("'++'", self.coerce_int_to_float(a) + self.coerce_int_to_float(b))
        raise RuntimeEvalError("matrix elements must be numeric for '++'")

    def values_equal(self, a, b):
        if isinstance(a, bool) or isinstance(b, bool):
            return type(a) is type(b) and a == b
        if self.is_num(a) and self.is_num(b):
            return self.coerce_int_to_float(a) == self.coerce_int_to_float(b)
        if isinstance(a, list) and isinstance(b, list):
            return len(a) == len(b) and all(self.values_equal(x, y) for x, y in zip(a, b))
        if isinstance(a, dict) and isinstance(b, dict):
            return set(a.keys()) == set(b.keys()) and all(self.values_equal(a[k], b[k]) for k in a)
        return type(a) is type(b) and a == b

    def eval_matmul(self, a, b):
        if not isinstance(a, list) or not isinstance(b, list) or not a or not b:
            raise RuntimeEvalError("invalid matrix operands")
        a_2d = all(isinstance(r, list) for r in a)
        b_2d = all(isinstance(r, list) for r in b)
        def dot_vec(u, v):
            if len(u) != len(v):
                raise RuntimeEvalError("dimension mismatch")
            acc = 0
            has_float = any(isinstance(x, float) for x in u + v)
            for x, y in zip(u, v):
                if has_float:
                    prod = self.check_float_finite("dot/matmul", float(x) * float(y))
                    acc = self.check_float_finite("dot/matmul", float(acc) + prod)
                else:
                    prod = self.check_int_range("dot/matmul", x * y)
                    acc = self.check_int_range("dot/matmul", acc + prod)
            return acc
        if not a_2d and not b_2d:
            return dot_vec(a, b)
        if a_2d and b_2d:
            cols_b = [[b[r][c] for r in range(len(b))] for c in range(len(b[0]))]
            return [[dot_vec(row, col) for col in cols_b] for row in a]
        if a_2d and not b_2d:
            return [dot_vec(row, b) for row in a]
        cols_b = [[b[r][c] for r in range(len(b))] for c in range(len(b[0]))]
        return [dot_vec(a, col) for col in cols_b]

    def eval_func_call(self, frames, fc):
        _, name, arg_exprs = fc
        args = [self.eval_expr(frames, a) for a in arg_exprs]
        _, binding = self.lookup(frames, name)
        if binding is not None:
            if binding[0] != 'func':
                raise RuntimeEvalError(f"'{name}' is not a function")
            _, params, body, closure_frames = binding
            call_frames = [{}] + list(closure_frames)
            for p, v in zip(params, args):
                call_frames[0][p] = ('var', v, False)
            try:
                self.exec_stmts(call_frames, body)
            except _ReturnSignal as sig:
                return sig.value
            return None
        return self.eval_builtin(name, args)

    def eval_builtin(self, name, args):
        if name == 'input':
            return self.inputs.pop(0) if self.inputs else ""
        if name == 'len':
            return len(args[0])
        if name == 'split':
            s, sep = args
            if s == "":
                return []
            if sep == " ":
                return s.split()
            if sep == "":
                return list(s)
            return s.split(sep)
        if name in ('zeros', 'ones'):
            fill = 0 if name == 'zeros' else 1
            def build(dims):
                if len(dims) == 1:
                    return [fill] * dims[0]
                return [build(dims[1:]) for _ in range(dims[0])]
            return build(args)
        if name == 'reshape':
            m, dims = args
            flat = []
            def flatten(x):
                if isinstance(x, list):
                    for el in x: flatten(el)
                else:
                    flat.append(x)
            flatten(m)
            def rebuild(ds, arr):
                if len(ds) == 1:
                    return arr[:ds[0]]
                chunk = 1
                for d in ds[1:]: chunk *= d
                return [rebuild(ds[1:], arr[i*chunk:(i+1)*chunk]) for i in range(ds[0])]
            return rebuild(dims, flat)
        if name == 'dot':
            return self.eval_matmul(args[0], args[1])
        if name in ('to_int', 'int'):
            v = args[0]
            if isinstance(v, bool): return 1 if v else 0
            if isinstance(v, int): return self.check_int_range("'to_int'", v)
            if isinstance(v, float):
                self.check_float_finite("'to_int'", v)
                try:
                    return self.check_int_range("'to_int'", int(v))
                except OverflowError:
                    raise RuntimeEvalError("numeric limit exceeded in 'to_int': integer value out of 64-bit signed range")
            if isinstance(v, str):
                try:
                    return self.check_int_range("'to_int'", int(v.strip()))
                except ValueError:
                    try:
                        d = float(v.strip())
                    except ValueError:
                        raise RuntimeEvalError(f"cannot convert string {v!r} to int")
                    self.check_float_finite("'to_int'", d)
                    return self.check_int_range("'to_int'", int(d))
            raise RuntimeEvalError(f"cannot convert {v!r} to int")
        if name in ('to_float', 'float'):
            v = args[0]
            if isinstance(v, bool): return 1.0 if v else 0.0
            if isinstance(v, int):
                try:
                    return self.check_float_finite("'to_float'", float(v))
                except OverflowError:
                    raise RuntimeEvalError("numeric limit exceeded in 'to_float': floating-point value out of range")
            if isinstance(v, float):
                return self.check_float_finite("'to_float'", v)
            if isinstance(v, str):
                s_tr = v.strip()
                try:
                    return self.check_float_finite("'to_float'", float(s_tr))
                except ValueError:
                    try:
                        return self.check_float_finite("'to_float'", float(int(s_tr)))
                    except (ValueError, OverflowError):
                        raise RuntimeEvalError(f"cannot convert string {v!r} to float")
            raise RuntimeEvalError(f"cannot convert {v!r} to float")
        if name in ('to_string', 'str'):
            return self.render(args[0])
        if name in ('to_bool', 'bool'):
            return bool(args[0])
        raise RuntimeEvalError(f"undeclared function '{name}'")

def check_lexical_errors(toks):
    for t in toks:
        if t.cls == 'LexicalError':
            if isinstance(t.val, str) and len(t.val) == 1:
                raise ValueError(f"Lexical error at {t.pos}: unexpected character {t.val!r}")
            raise ValueError(f"Lexical error at {t.pos}: {t.val}")

# Parse quickSortV1
p1 = Parser(v1_toks)
ast1 = p1.parse_program()
print("\n=== quickSortV1 PARSED & SEMANTICALLY VALIDATED! ===")
print(f"Total top-level AST nodes: {len(ast1)}")
print("Symbol Table (escopo#nome) for quickSortV1:")
for t1, t2, is_c in reversed(p1.symtable):
    tag = " [const]" if is_c else ""
    print(f"  {t1}{tag} -> {t2}")
v1_keys = {t1.val for t1, _, _ in p1.symtable}
assert "global.quicksort_1#lista" in v1_keys and "global.quicksort_1#pivo" in v1_keys
assert "global.quicksort_1.lc_2#x" in v1_keys and "global.quicksort_1.lc_3#x" in v1_keys
assert "global#entrada" in v1_keys and "global#intercala_1" in v1_keys
assert p1.symtable_lookup_scoped("x") is None, "List comprehension var 'x' leaked!"

# Parse quickSortV2
p2 = Parser(v2_toks)
ast2 = p2.parse_program()
print("\n=== quickSortV2 PARSED & SEMANTICALLY VALIDATED! ===")
print(f"Total top-level AST nodes: {len(ast2)}")
print("Symbol Table (escopo#nome) for quickSortV2:")
for t1, t2, is_c in reversed(p2.symtable):
    tag = " [const]" if is_c else ""
    print(f"  {t1}{tag} -> {t2}")
v2_keys = {t1.val for t1, _, _ in p2.symtable}
assert "global.quicksort_2#arr" in v2_keys and "global.mergesort_2#arr" in v2_keys and "global#main" in v2_keys
assert "global.quicksort_2.if_1.for_2#j" in v2_keys
assert "global.quicksort_2.if_1.for_2.if_3#temp" in v2_keys
assert "global.quicksort_2.if_1#temp" in v2_keys
assert "global.main.for_10#k" in v2_keys and "global.main.for_10#val" in v2_keys

# ==================== EDGE CASE UNIT TESTS ====================
print("\n=== RUNNING EDGE CASE TESTS ===")
test_cases = [
    ("Empty block", "def f() {} f();"),
    ("If-Else-If ladder", """
        x = 1;
        if (x < 0) {
            y = -1;
        } else if (x == 0) {
            y = 0;
        } else {
            y = 1;
        }
    """),
    ("Slices variants", """
        l = [1, 2, 3, 4, 5, 6];
        i = 0;
        a = l[:];
        b = l[1:];
        c = l[:5];
        d = l[1:5];
        e = l[i];
    """),
    ("Multidimensional Index", """
        mat = [[1, 2], [3, 4]];
        i = 0;
        j = 1;
        val = 99;
        x = mat[i, j];
        mat[i, j] = val;
    """),
    ("List comprehension without if", "items = [1, 2, 3]; res = [x * 2 for x in items];"),
    ("List comprehension with if", "items = [1, 2, 3]; res = [x for x in items if x % 2 == 0];"),
    ("Dictionary empty and with pairs", """
        d1 = {};
        d2 = {"key1": 10, "key2": "val"};
    """),
    ("Power operator", "z = 2 ** 3 ^ 4;"),
    ("Negative int power promoted to float", "z = 2 ** -1;"),
    ("Unary operators and precedence", "x = 3; y = 4; res = -x + +y * 2;"),
    ("Logical operators precedence", "a = true; b = false; c = true; d = false; flag = a and b or not c and d;"),
    ("Const variants (float, string, bool, id)", """
        const PI = 3.14;
        const MSG = "hello";
        const FLAG = true;
        const OTHER_FLAG = false;
        const REF = PI;
    """),
    ("Model with subprogram and assignment", """
        model Network {
            w = [[1, 2], [3, 4]];
            b = [0, 0];
            def forward(x) {
                return x @ w + b;
            }
        }
    """),
    ("Tensor matmul, string cat, modulo, assign ops", """
        a = [[1, 2]];
        b = [[3], [4]];
        c = a @ b;
        s = "hello " cat "world";
        rem = 10 % 3;
        w = 1;
        loss = 100;
        w *= 2;
        loss /= 10;
    """),
    ("Enum single member", "enum Single { OnlyOne }"),
    ("Return without expr", "def stop() { return; }"),
    ("Return int+float widening and bare early return", """
        def maybe_num(flag) {
            if (flag) {
                return;
            }
            if (not flag) {
                return 1;
            }
            return 2.5;
        }
        v = maybe_num(false) + 1;
    """),
    ("While loop", "count = 5; while (count > 0) { count -= 1; }"),
    ("Consecutive list comprehensions isolated scope", """
        lista = [1, 2, 3, 6, 7];
        a = [x for x in lista if x < 5];
        b = [x for x in lista if x >= 5];
    """),
    ("Chained matrix multiplication, zeros, ones, reshape, dot", """
        m1 = zeros(2, 3);
        m2 = ones(3, 4);
        m3 = zeros(4, 2);
        res = (m1 @ m2) @ m3;
        r2 = reshape([[1, 2, 3, 4]], [2, 2]) @ [[1], [2]];
        d = dot([1, 2], [3, 4]);
    """),
    ("Built-in conversions and dict string indexing", """
        n = to_int("42") + 1;
        f = to_float(3) + 0.5;
        parts = split("a b", " ");
        cfg = {"lr": 0.01};
        v = cfg["lr"];
    """),
    ("Deeply nested hierarchical scopes (model -> def -> if -> for -> lc)", """
        model Net {
            def run(xs) {
                if (len(xs) > 0) {
                    for (item in xs) {
                        ys = [x for x in xs];
                    }
                }
            }
        }
    """),
    ("Sibling nested functions with same name (no scope collision)", """
        def f1() {
            def helper(x) { return x; }
            return helper(1);
        }
        def f2() {
            def helper(x) { return x; }
            return helper(2);
        }
    """),
    ("Const zero shadowed by non-zero const in inner scope", """
        const Z = 0;
        const Z2 = Z;
        const NONZ = 5;
        def safe() {
            const Z = 2;
            return 10 / Z;
        }
    """),
    ("Nested same-name function shadows outer signature", """
        def f(a) {
            def f(a, b) {
                return a + b;
            }
            return f(a, 1);
        }
        r = f(5);
    """),
    ("Nested traditional for loops inside function", """
        def work() {
            total = 0;
            for (i = 0; i < 3; i += 1) {
                for (j = 0; j < 2; j += 1) {
                    total += i + j;
                }
            }
            return total;
        }
    """),
    ("Const in sibling if/else blocks with different zero flags", """
        def branch(flag) {
            if (flag) {
                const D = 0;
                a = D + 1;
            } else {
                const D = 2;
                b = 10 / D;
            }
        }
    """),
    ("Outer zero const shadowed by param and list comprehension", """
        const Z = 0;
        def use_param(Z) {
            Z = 5;
            return 10 / Z;
        }
        xs = [1, 2, 3];
        ys = [10 / Z for Z in xs];
    """),
    ("Nested list comprehensions inside function", """
        def flatten_like(mat) {
            res = [[y for y in row] for row in mat];
            return res;
        }
    """),
    ("Reassignment preserves original declaration key position", """
        x = 1;
        x = 2;
    """)
]

for name, code in test_cases:
    try:
        toks = scan(code)
        p = Parser(toks)
        ast = p.parse_program()
        keys = {t1.val for t1, _, _ in p.symtable}
        if name == "Consecutive list comprehensions isolated scope":
            assert p.symtable_lookup_scoped("x") is None
            assert "global.lc_1#x" in keys and "global.lc_2#x" in keys
        elif name == "Model with subprogram and assignment":
            assert "global#Network" in keys
            assert "global.Network#w" in keys
            assert "global.Network#forward" in keys
            assert "global.Network.forward#x" in keys
            assert p.is_const_key("global#Network")
        elif name == "If-Else-If ladder":
            assert "global.if_1#y" in keys
            assert "global.if_2#y" in keys
            assert "global.else_3#y" in keys
        elif name == "Negative int power promoted to float":
            assert p.var_types["global#z"] == "TFloat"
        elif name == "Return int+float widening and bare early return":
            assert p.func_sigs["global#maybe_num"] == ((1, 1), "TFloat")
            assert p.var_types["global#v"] == "TFloat"
        elif name == "Empty block":
            assert p.func_sigs["global#f"] == ((0, 0), "TVoid")
        elif name == "Deeply nested hierarchical scopes (model -> def -> if -> for -> lc)":
            assert "global.Net.run.if_1.for_2#item" in keys
            assert "global.Net.run.if_1.for_2#ys" in keys
            assert "global.Net.run.if_1.for_2.lc_3#x" in keys
        elif name == "Sibling nested functions with same name (no scope collision)":
            assert "global.f1#helper" in keys and "global.f1.helper#x" in keys
            assert "global.f2#helper" in keys and "global.f2.helper#x" in keys
        elif name == "Const zero shadowed by non-zero const in inner scope":
            assert p.is_const_zero_key("global#Z")
            assert p.is_const_zero_key("global#Z2")
            assert p.is_const_key("global#NONZ") and not p.is_const_zero_key("global#NONZ")
            assert p.is_const_key("global.safe#Z") and not p.is_const_zero_key("global.safe#Z")
            assert p.lookup_by_key("global#Z2")[1].cls == "IntLiteral" and p.lookup_by_key("global#Z2")[1].val == 0
        elif name == "Enum single member":
            assert p.is_const_key("global#Single") and p.is_const_key("global#OnlyOne")
        elif name == "Nested same-name function shadows outer signature":
            assert "global#f" in keys and "global.f#a" in keys
            assert "global.f#f" in keys and "global.f.f#a" in keys and "global.f.f#b" in keys
            assert p.func_sigs["global#f"] == ((1, 1), "TDynamic")
            assert p.func_sigs["global.f#f"] == ((2, 2), "TDynamic")
        elif name == "Nested traditional for loops inside function":
            assert "global.work#total" in keys
            assert "global.work.for_1#i" in keys
            assert "global.work.for_1.for_2#j" in keys
        elif name == "Const in sibling if/else blocks with different zero flags":
            assert p.is_const_zero_key("global.branch.if_1#D")
            assert p.is_const_key("global.branch.else_2#D") and not p.is_const_zero_key("global.branch.else_2#D")
        elif name == "Outer zero const shadowed by param and list comprehension":
            assert p.is_const_zero_key("global#Z")
            assert not p.is_const_key("global.use_param#Z")
            assert not p.is_const_key("global.lc_1#Z")
        elif name == "Nested list comprehensions inside function":
            assert "global.flatten_like.lc_1#row" in keys
            assert "global.flatten_like.lc_1.lc_2#y" in keys
        elif name == "Reassignment preserves original declaration key position":
            entry = p.lookup_by_key("global#x")
            assert " 2 " in entry[0].pos, f"Expected line 2 declaration pos, got {entry[0].pos}"
            assert entry[1].cls == "IntLiteral" and entry[1].val == 2
        print(f"  PASS: {name} ({len(ast)} stmts, {len(p.symtable)} symbols)")
    except Exception as e:
        print(f"  FAIL: {name} -> {e}")
        sys.exit(1)

# Scope stack normalization invariants (defensive empty scope_stack handling)
p_empty = Parser([])
p_empty.scope_stack = []
p_empty.enter_named_scope("foo")
assert p_empty.scope_stack == ["global.foo", "global"], f"Unexpected stack: {p_empty.scope_stack}"
p_empty.exit_scope()
assert p_empty.scope_stack == ["global"], f"Unexpected stack after exit: {p_empty.scope_stack}"
p_empty.scope_stack = []
p_empty.enter_anon_scope("if")
assert p_empty.scope_stack == ["global.if_1", "global"], f"Unexpected anon stack: {p_empty.scope_stack}"
p_empty.exit_scope()
assert p_empty.scope_stack == ["global"], f"Unexpected anon stack after exit: {p_empty.scope_stack}"
p_empty.scope_stack = []
p_empty.exit_scope()
assert p_empty.scope_stack == ["global"], f"Unexpected empty exit stack: {p_empty.scope_stack}"
print("  PASS: Scope stack empty normalization invariants")

print("\n=== RUNNING NEGATIVE SYNTAX TESTS (MUST REJECT) ===")
negative_syntax_cases = [
    ("Empty enum definition", "enum Empty {}"),
    ("Const declaration with complex expression", "const BAD = 1 + 2;"),
    ("Const declaration with signed non-numeric literal", "const BAD = -true;"),
    ("Empty assignment RHS", "x = ;"),
    ("Disallowed var keyword", "var x : int = 10;"),
    ("Unterminated block (missing '}')", "def f() {\n    x = 1;\n"),
    ("Missing '{' on function definition", "def f(a)\n    return a;"),
    ("Python-style ':' instead of '{' on def", "def f(a): { return a; }"),
    ("Missing ';' inside function", "def f(a) {\n    x = a + 1\n    return x;\n}"),
    ("Missing ';' at EOF", "x = 1"),
    ("Missing '{' on if statement", "if (true)\n    x = 1;"),
    ("Missing '}' on if block inside function", "def f() {\n    if (true) {\n        x = 1;\n}"),
    ("Extra unmatched '}' at top level", "def f() { return 1; }\n}"),
    ("Disallowed increment operator ++", "i++;")
]

for name, code in negative_syntax_cases:
    try:
        toks = scan(code)
        p = Parser(toks)
        ast = p.parse_program()
        print(f"  FAILED TO REJECT (Unexpected Success): {name}")
        sys.exit(1)
    except SyntaxError as e:
        print(f"  PASS (SyntaxError): {name} -> {e}")
    except Exception as e:
        print(f"  UNEXPECTED EXCEPTION TYPE ({type(e).__name__}): {name} -> {e}")
        sys.exit(1)

print("\n=== RUNNING NEGATIVE SEMANTIC TESTS (MUST REJECT) ===")
negative_semantic_cases = [
    ("Undeclared variable in expression", "y = nao_existe + 1;"),
    ("List comprehension var used outside", "l = [1, 2]; a = [x for x in l]; y = x;"),
    ("Compound assign on undeclared var", "z += 1;"),
    ("Reassign to const", "const PI = 3.14; PI = 3.15;"),
    ("Const initialized with mutable var", "a = 10; const C = a;"),
    ("Const initialized with function", "def f() { return 1; } const C = f;"),
    ("Overwrite function with variable", "def f(a) { return a; } f = 42;"),
    ("Overwrite model with variable", "model Net { w = 1; } Net = 10;"),
    ("Use void function in expression", "def show(x) { print(x); } y = show(1);"),
    ("Inconsistent return types in function", 'def bad(flag) { if (flag) { return 1; } return "str"; }'),
    ("Return directly inside model nested in function", "def outer() { model M { return 1; } }"),
    ("Compound /= by zero literal", "x = 10; x /= 0;"),
    ("Compound /= by zero constant", "const Z = 0; x = 10; x /= Z;"),
    ("Call undeclared function", "inexistente(1, 2);"),
    ("Function call with wrong arity", "def f(a, b) { return a; } f(1);"),
    ("Incompatible types in '+'", 'x = 10 + "texto";'),
    ("Non-boolean condition in if/while", "if (123) { x = 1; }"),
    ("Return outside function", "return 10;"),
    ("Duplicate const in same scope", "const DUP = 1; const DUP = 2;"),
    ("Duplicate enum reports line 2 (not line 3)", "enum Cor { Vermelho, Azul }\nenum Cor { Verde }\nx = 1;"),
    ("Division by zero literal", "x = 10 / 0;"),
    ("Division by zero constant", "const Z = 0; x = 10 / Z;"),
    ("Division by negative zero int constant", "const Z = -0; x = 10 / Z;"),
    ("Division by negative zero float constant", "const Z = -0.0; x = 10 / Z;"),
    ("Division by chained zero constant", "const Z = 0; const Z2 = Z; x = 10 / Z2;"),
    ("Modulo by local float zero constant", "def f() { const Z = 0.0; return 10 % Z; }"),
    ("Division by shadowed local zero constant", "const A = 1; def f() { const A = 0; return 10 / A; }"),
    ("Division by self-named shadowed zero constant", "const Z = 0; def f() { const Z = Z; return 10 / Z; }"),
    ("Division by zero const in sibling else block", "def f(flag) { if (flag) { const D = 2; a = 10 / D; } else { const D = 0; b = 10 / D; } }"),
    ("Local const does not leak outside if block", "def f() { if (true) { const C = 1; } x = C; }"),
    ("Traditional for-loop init var does not leak outside loop", "def work() { for (i = 0; i < 3; i += 1) { x = i; } y = i; }"),
    ("Nested same-name function arity mismatch", "def f(a) { def f(a, b) { return a + b; } return f(a); }"),
    ("Reassign enum member", "enum Color { Red, Blue } Red = 1;"),
    ("Matrix dimension mismatch (2x3) @ (4x2)", "a = zeros(2, 3); b = ones(4, 2); c = a @ b;"),
    ("Chained matrix dimension mismatch (2x3)@(3x4)@(5x1)", "a = zeros(2, 3); b = ones(3, 4); c = zeros(5, 1); r = (a @ b) @ c;"),
    ("Matrix x vector dimension mismatch", "a = [[1, 2, 3], [4, 5, 6]]; v = [1, 2]; r = a @ v;"),
    ("Vector x matrix dimension mismatch", "v = [1, 2]; a = [[1], [2], [3]]; r = v @ a;"),
    ("Irregular matrix in '@'", "a = [[1, 2], [3]]; b = [[1], [2]]; c = a @ b;"),
    ("Non-numeric matrix elements in '@'", 'a = [["a", "b"]]; b = [["c"], ["d"]]; c = a @ b;'),
    ("Matrix addition dimension mismatch in '++'", "a = [[1, 2], [3, 4]]; b = [[1, 2, 3], [4, 5, 6]]; c = a ++ b;"),
    ("Irregular matrix in '++'", "a = [[1, 2], [3]]; b = [[1, 2], [3]]; c = a ++ b;"),
    ("Non-numeric matrix elements in '++'", 'a = [["a", "b"]]; b = [["c", "d"]]; c = a ++ b;'),
    ("Scalar operands in '++'", "x = 1 ++ 2;"),
    ("Dot product dimension mismatch", "d = dot([1, 2], [3, 4, 5]);"),
    ("Reshape element count mismatch", "r = reshape(zeros(2, 3), [2, 2]);"),
    ("Zeros non-positive dimension", "m = zeros(0, 3);"),
    ("Indexing non-indexable scalar", "x = 10; y = x[0];"),
    ("Too many indices for 2D matrix", "m = [[1, 2], [3, 4]]; x = m[0, 1, 2];"),
    ("String immutability on indexed assignment", 's = "abc"; s[0] = "x";'),
    ("Slice assignment rejected statically", "a = [1, 2, 3]; a[0:2] = [9];"),
    ("Nested slice assignment rejected statically", "m = [[1, 2], [3, 4]]; m[0:1][0] = [9];"),
    ("Invalid dict key type (int)", 'd = {"a": 1}; x = d[0];'),
    ("Invalid 'in' left operand on string", 'x = 1 in "abc";'),
    ("Invalid built-in argument type: len(42)", "x = len(42);"),
    ("Invalid built-in argument type: split(123, ...)", 'x = split(123, " ");'),
    ("Invalid boolean ordering: true < false", "x = true < false;"),
    ("Invalid logical operands: 1 and 2", "x = 1 and 2;"),
    ("Invalid unary not on int", "x = not 1;"),
    ("Invalid unary minus on string", 'x = -"abc";'),
    ("Compound assign type mismatch: str -= str", 's = "a"; s -= "b";'),
    ("Compound assign type mismatch: str += int", 's = "a"; s += 1;'),
    ("Duplicate function parameter", "def f(a, a) { return a; }")
]

for name, code in negative_semantic_cases:
    try:
        toks = scan(code)
        p = Parser(toks)
        ast = p.parse_program()
        print(f"  FAILED TO REJECT (Unexpected Success): {name}")
        sys.exit(1)
    except SemanticError as e:
        print(f"  PASS (SemanticError): {name} -> {e}")
    except Exception as e:
        print(f"  UNEXPECTED EXCEPTION TYPE ({type(e).__name__}): {name} -> {e}")
        sys.exit(1)

print("\n=== RUNNING PROBLEMS 1..6 + EVALUATOR END-TO-END TESTS ===")
problem_runs = [
    ("problems/problem_1.pe", [], ["Resultado de x^2 - y + c = 15.0"]),
    ("problems/problem_2.pe", ["10", "30", "60", "80", "-1"], ["[0, 25]: 1", "[26, 50]: 1", "[51, 75]: 1", "[76, 100]: 1"]),
    ("problems/problem_3.pe", ["2 2", "1 2", "3 4", "2 2", "5 6", "7 8"], [
        "Soma:", "6.0 8.0 ", "10.0 12.0 ", "Produto:", "19.0 22.0 ", "43.0 50.0 "
    ]),
    ("problems/problem_4.pe", [], [
        "p = 1/2: numerador = 1, denominador = 2",
        "q = 3/4: numerador = 3, denominador = 4",
        "r = 2/4: numerador = 1, denominador = 2",
        "p == q? false",
        "p == r? true",
        "p + q: numerador = 5, denominador = 4",
        "-p: numerador = -1, denominador = 2",
        "p - q: numerador = -1, denominador = 4",
        "p * q: numerador = 3, denominador = 8",
        "inverso de q: numerador = 4, denominador = 3",
        "p / q: numerador = 2, denominador = 3",
    ]),
    ("problems/problem_5.pe", ["48", "18"], ["MDC = 6"]),
    ("problems/problem_6.pe", ["10 5 15 3 7"], [
        "Chave minima: 3 (nivel 2)",
        "Chave maxima: 15 (nivel 1)",
        "Arvore nivel a nivel:",
        "Nivel 0: 10 ",
        "Nivel 1: 5 15 ",
        "Nivel 2: 3 7 ",
    ]),
]

haskell_scope_runs = [
    ("A: undeclared variable", "print(x);\n",
     ["Semantic error at line 1, column 7: undeclared variable 'x'"]),
    ("A: undeclared variable in multi-line dict", 'd = {\n  "a": 1,\n  "b": nada\n};\n',
     ["Semantic error at line 3, column 8: undeclared variable 'nada'"]),
    ("A: if block variable does not leak", "if (true) { a = 1; }\nprint(a);\n",
     ["Semantic error at line 2, column 7: undeclared variable 'a'"]),
    ("A: function used as variable", "def f() { return 1; }\nx = f;\n",
     ["Semantic error at line 2, column 5: 'f' is a function, not a variable"]),
    ("A: parameter called as function", "def h() { return 1; }\ndef f(h) { return h(); }\nprint(f(5));\n",
     ["Semantic error: 'h' is a variable, not a function (at line 2, column 22)"]),
    ("A: model visible in its own body", "model M { print(M); }\n",
     ["M"]),
    ("B: duplicate const in same scope", "const X = 1;\nconst X = 2;\n",
     ["Semantic error at line 2, column 7: variable already declared"]),
    ("B: const duplicating parameter", "def f(a) { const a = 1; return a; }\n",
     ["Semantic error at line 1, column 18: variable already declared"]),
    ("C: lexical scope between sibling functions",
     "def g() { x = 2; return x; }\ndef f() { x = 1; y = g(); return x + y; }\nprint(f());\n",
     ["3"]),
    ("C: same name with different types in sibling functions",
     'def f() { x = 1; return x + 1; }\ndef g() { x = "a"; return x cat "b"; }\nprint(f());\nprint(g());\n',
     ["2", "ab"]),
    ("D: four nested shadowing levels",
     'v = "g";\ndef f() { const v = "f"; def g() { const v = "g2"; if (true) { const v = "if"; print(v); } print(v); } g(); print(v); }\nf();\nprint(v);\n',
     ["if", "g2", "f", "g"]),
    ("D: for-in variable shadows outer", "e = 100;\nfor (e in [1, 2]) { print(e); }\nprint(e);\n",
     ["1", "2", "100"]),
    ("D: parameter shadows global", "x = 1;\ndef f(x) { return x; }\nprint(f(2));\nprint(x);\n",
     ["2", "1"]),
    ("A: signed const int and float",
     "const A = -5;\nconst B = -1.5;\nconst C = +10;\nconst D = +2.5;\nprint(A);\nprint(B);\nprint(C);\nprint(D);\n",
     ["-5", "-1.5", "10", "2.5"]),
    ("E: matrix addition '++' and list concat '+'",
     "a = [[1, 2], [3, 4]];\nb = [[5, 6.5], [7, 8]];\nprint(a ++ b);\nprint([1, 2] + [3, 4]);\n",
     ["[[6, 8.5], [10, 12]]", "[1, 2, 3, 4]"]),
    ("E: dynamic irregular matrix rejected in '++'",
     "def f(a, b) { return a ++ b; }\nprint(f([[1, 2], [3]], [[1, 2], [3]]));\n",
     ["Runtime error: operator '++' cannot be applied to irregular matrix"]),
    ("E: slice assignment rejected statically",
     "a = [1, 2, 3];\na[0:2] = [9];\n",
     ["Semantic error at line 2, column 1: slice assignment with ':' is not supported"]),
]

for path, stdin_lines, expected_out in problem_runs:
    with open(path, 'r', encoding='utf-8') as f:
        code = f.read()
    toks = scan(code)
    check_lexical_errors(toks)
    p = Parser(toks)
    ast = p.parse_program()
    ev = Evaluator(inputs=stdin_lines)
    out = ev.execute_program(ast)
    assert out == expected_out, f"{path} output mismatch!\n  Expected: {expected_out}\n  Got:      {out}"
    print(f"  PASS (E2E): {path} -> {len(out)} lines verified")

# Evaluator feature & error tests
runtime_tests = [
    ("Coercion int->float, compound reassign, negative pow, equality", """
        x = 1;
        x += 2.5;
        print(x);
        print(2 ** -1);
        print(1 == 1.0);
        print(1 < 1.5);
    """, [], ["3.5", "0.5", "true", "true"]),
    ("Short-circuit logical operators", """
        z = 0;
        print(false and (10 / z == 1));
        print(true or (10 / z == 1));
    """, [], ["false", "true"]),
    ("Indexed reassignment & matrix matmul/reshape/dot", """
        a = [10, 20, 30];
        a[1] += 5;
        print(a);
        m = reshape([[1, 2, 3, 4]], [2, 2]) @ [[1], [2]];
        print(m);
        print(dot([1, 2.5], [2, 4]));
    """, [], ["[10, 25, 30]", "[[5], [11]]", "12.0"]),
    ("Signed numeric const int and float", """
        const A = -5;
        const B = -1.5;
        const C = +10;
        const D = +2.5;
        const E = B;
        const MIN_LIT = -9223372036854775807;
        print(A);
        print(B);
        print(C);
        print(D);
        print(E);
        print(MIN_LIT);
    """, [], ["-5", "-1.5", "10", "2.5", "-1.5", "-9223372036854775807"]),
]
for name, code, stdin_lines, expected_out in runtime_tests:
    toks = scan(code)
    check_lexical_errors(toks)
    p = Parser(toks)
    ast = p.parse_program()
    ev = Evaluator(inputs=stdin_lines)
    out = ev.execute_program(ast)
    assert out == expected_out, f"{name} mismatch: expected {expected_out}, got {out}"
    print(f"  PASS (Runtime): {name}")

# Lexical error detection check
try:
    bad_toks = scan("x = $;")
    check_lexical_errors(bad_toks)
    print("  FAILED TO REJECT lexical error '$'")
    sys.exit(1)
except ValueError as e:
    print(f"  PASS (LexicalError): {e}")

# Runtime division by zero via dynamic var (caught cleanly without crash)
try:
    toks = scan("def f(d) { return 10 / d; } print(f(0));")
    p = Parser(toks)
    ast = p.parse_program()
    Evaluator().execute_program(ast)
    print("  FAILED TO REJECT runtime division by zero")
    sys.exit(1)
except RuntimeEvalError as e:
    print(f"  PASS (RuntimeError): dynamic division by zero -> {e}")

# Numeric limit / overflow checks (lexical and runtime)
boundary_toks = scan("mx = 9223372036854775807; mn = (-9223372036854775807) - 1; print(mx); print(mn);")
check_lexical_errors(boundary_toks)
boundary_ast = Parser(boundary_toks).parse_program()
boundary_out = Evaluator().execute_program(boundary_ast)
assert boundary_out == ["9223372036854775807", "-9223372036854775808"], f"Boundary mismatch: {boundary_out}"
print("  PASS (NumericBounds): 64-bit signed int min/max boundaries accepted")

lexical_limit_cases = [
    ("Huge integer literal (10^62)", f"x = {'1' + '0' * 62};"),
    ("Integer literal maxBound + 1", "x = 9223372036854775808;"),
    ("Float literal overflow", f"x = {'1' + '0' * 310}.0;"),
    ("Const negative integer literal overflow (-maxBound - 1)", "const X = -9223372036854775808;"),
    ("Const negative float literal overflow", f"const X = -{'1' + '0' * 310}.0;"),
]
for name, code in lexical_limit_cases:
    try:
        toks = scan(code)
        check_lexical_errors(toks)
        print(f"  FAILED TO REJECT lexical limit: {name}")
        sys.exit(1)
    except ValueError as e:
        assert "numeric limit exceeded" in str(e), f"Unexpected lexical error message for {name}: {e}"
        print(f"  PASS (LexicalLimit): {name} -> {e}")

runtime_limit_cases = [
    ("Int addition overflow", "x = 9223372036854775807 + 1;"),
    ("Int subtraction underflow", "mn = (-9223372036854775807) - 1; x = mn - 1;"),
    ("Int multiplication overflow", "x = 9223372036854775807 * 2;"),
    ("Int power overflow (10 ** 30)", "x = 10 ** 30;"),
    ("Int power overflow (2 ** 1000000)", "x = 2 ** 1000000;"),
    ("Unary negation on minBound", "mn = (-9223372036854775807) - 1; x = -mn;"),
    ("Int division overflow (minBound / -1)", "mn = (-9223372036854775807) - 1; x = mn / (-1);"),
    ("Float multiplication overflow", "x = (10.0 ** 200) * (10.0 ** 200);"),
    ("Float power overflow", "x = 10.0 ** 400;"),
    ("Dot product int overflow", "x = dot([9223372036854775807], [2]);"),
    ("to_int string overflow", 'x = to_int("99999999999999999999999999999");'),
    ("to_int float overflow", "x = to_int(10.0 ** 30);"),
    ("to_float string overflow", f'x = to_float("{"1" + "0" * 400}.0");'),
]
for name, code in runtime_limit_cases:
    try:
        toks = scan(code)
        check_lexical_errors(toks)
        ast = Parser(toks).parse_program()
        Evaluator().execute_program(ast)
        print(f"  FAILED TO REJECT runtime limit: {name}")
        sys.exit(1)
    except RuntimeEvalError as e:
        assert "numeric limit exceeded" in str(e), f"Unexpected runtime error message for {name}: {e}"
        print(f"  PASS (RuntimeLimit): {name} -> {e}")

print("\n=== RUNNING HASKELL BUILD + PROBLEMS 1..6 + SCOPE CASES ON THE REAL BINARY ===")
ghc = shutil.which("ghc")
if ghc is None:
    print("  SKIP (Haskell): ghc not found in PATH")
else:
    lang_dir = os.path.join(os.path.dirname(os.path.abspath(__file__)), "corbieProgrammingLanguage")
    with tempfile.TemporaryDirectory() as build_dir:
        exe = os.path.join(build_dir, "parser.exe")
        build = subprocess.run([ghc, "--make", "parser.hs", "Scanner.hs", "-outputdir", build_dir, "-o", exe],
                               cwd=lang_dir, capture_output=True, text=True)
        if build.returncode != 0:
            print("  FAIL (Haskell build):")
            print(build.stdout + build.stderr)
            sys.exit(1)
        print("  PASS (Haskell build): parser.hs compiled and linked")
        marker = "=== Execution Output ===\n"
        for path, stdin_lines, expected_out in problem_runs:
            run = subprocess.run([exe, path], input="".join(line + "\n" for line in stdin_lines),
                                 capture_output=True, text=True, timeout=60)
            if marker not in run.stdout:
                print(f"  FAIL (Haskell E2E): {path} produced no execution output")
                print(run.stdout + run.stderr)
                sys.exit(1)
            out = run.stdout.split(marker, 1)[1].splitlines()
            assert out == expected_out, f"{path} Haskell output mismatch!\n  Expected: {expected_out}\n  Got:      {out}"
            print(f"  PASS (Haskell E2E): {path} -> {len(out)} lines verified")
        scope_src = os.path.join(build_dir, "scope_case.pe")
        for name, code, expected_out in haskell_scope_runs:
            with open(scope_src, "w", encoding="utf-8") as f:
                f.write(code)
            run = subprocess.run([exe, scope_src], capture_output=True, text=True, timeout=60)
            if marker in run.stdout:
                out = run.stdout.split(marker, 1)[1].splitlines()
            else:
                out = run.stdout.splitlines()
            assert out == expected_out, f"{name} Haskell output mismatch!\n  Expected: {expected_out}\n  Got:      {out}"
            print(f"  PASS (Haskell Scope): {name}")

print("\nALL POSITIVE, NEGATIVE SYNTAX, NEGATIVE SEMANTIC, AND E2E EVALUATOR TESTS PASSED!")


