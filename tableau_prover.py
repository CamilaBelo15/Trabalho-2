import re
from collections import deque

class Formula:
    def __str__(self): return self.__repr__()

class Var(Formula):
    def __init__(self, name): self.name = name
    def __repr__(self): return self.name

class Not(Formula):
    def __init__(self, sub): self.sub = sub
    def __repr__(self): return f"~{parenthesize(self.sub)}"

class And(Formula):
    def __init__(self, left, right): self.left, self.right = left, right
    def __repr__(self): return f"({self.left} & {self.right})"

class Or(Formula):
    def __init__(self, left, right): self.left, self.right = left, right
    def __repr__(self): return f"({self.left} | {self.right})"

class Implies(Formula):
    def __init__(self, left, right): self.left, self.right = left, right
    def __repr__(self): return f"({self.left} -> {self.right})"

class Iff(Formula):
    def __init__(self, left, right): self.left, self.right = left, right
    def __repr__(self): return f"({self.left} <-> {self.right})"

def parenthesize(f):
    if isinstance(f, Var): return f"{f}"
    return f"({f})"

_token_spec = [
    ('SKIP', r'[ \t]+'),
    ('LP',   r'\('),
    ('RP',   r'\)'),
    ('IFF',  r'<->'),
    ('IM',   r'->'),
    ('AND',  r'&'),
    ('OR',   r'\|'),
    ('NOT',  r'~'),
    ('VAR',  r'[A-Za-z][A-Za-z0-9_]*'),
]
_token_re = re.compile('|'.join(f'(?P<{n}>{p})' for n,p in _token_spec))

_prec = {
    'NOT': 5,
    'AND': 4,
    'OR': 3,
    'IM': 2,
    'IFF': 1
}
_assoc = {
    'NOT': 'right',
    'AND': 'left',
    'OR' : 'left',
    'IM' : 'right',
    'IFF': 'left'
}

def tokenize(s):
    pos = 0
    tokens = []
    while pos < len(s):
        m = _token_re.match(s, pos)
        if not m:
            raise SyntaxError(f"token error at {s[pos:]}")
        kind = m.lastgroup
        if kind != 'SKIP':
            tokens.append((kind, m.group(kind)))
        pos = m.end()
    return tokens

def parse(s):
    tokens = tokenize(s)
    output = []
    stack = []
    for kind, val in tokens:
        if kind == 'VAR':
            output.append(('VAR', val))
        elif kind == 'NOT':
            stack.append(('NOT', val))
        elif kind in ('AND','OR','IM','IFF'):
            while stack:
                topk, topv = stack[-1]
                if topk == 'LP': break
                if (_assoc[kind] == 'left' and _prec[kind] <= _prec[topk]) or (_assoc[kind]=='right' and _prec[kind] < _prec[topk]):
                    output.append(stack.pop())
                else:
                    break
            stack.append((kind,val))
        elif kind == 'LP':
            stack.append(('LP', val))
        elif kind == 'RP':
            while stack and stack[-1][0] != 'LP':
                output.append(stack.pop())
            if not stack: raise SyntaxError("mismatched paren")
            stack.pop()
    while stack:
        if stack[-1][0] in ('LP','RP'): raise SyntaxError("mismatched paren")
        output.append(stack.pop())
    
    st = []
    for kind, val in output:
        if kind == 'VAR':
            st.append(Var(val))
        elif kind == 'NOT':
            a = st.pop()
            st.append(Not(a))
        else:
            b = st.pop(); a = st.pop()
            if kind == 'AND': st.append(And(a,b))
            elif kind == 'OR': st.append(Or(a,b))
            elif kind == 'IM': st.append(Implies(a,b))
            elif kind == 'IFF': st.append(Iff(a,b))
    if len(st) != 1: raise SyntaxError("parse error")
    return st[0]

def is_literal(f):
    return isinstance(f, Var) or (isinstance(f, Not) and isinstance(f.sub, Var))

def negate(f):
    return Not(f)

def expand_formula(f):
    """
    Return tuple (type, list_of_formulas_or_branches)
    type: 'literal', 'alpha', 'beta'
    For alpha -> single branch with appended formulas (list)
    For beta -> list of alternative lists (each list is formulas added to a branch)
    """
    # literals
    if is_literal(f):
        return ('literal', [f])
    # Double negation
    if isinstance(f, Not) and isinstance(f.sub, Not):
        return ('alpha', [f.sub.sub])  # ~~A => A (alpha treated as single add)
    # AND: alpha
    if isinstance(f, And):
        return ('alpha', [f.left, f.right])
    # NOT OR => alpha: ~(A or B) => ~A and ~B
    if isinstance(f, Not) and isinstance(f.sub, Or):
        return ('alpha', [Not(f.sub.left), Not(f.sub.right)])
    # NOT IMPLIES => alpha: ~(A->B) => A and ~B
    if isinstance(f, Not) and isinstance(f.sub, Implies):
        return ('alpha', [f.sub.left, Not(f.sub.right)])
    # IFF: (A<->B) => (A->B) & (B->A) -> alpha (we can treat as alpha producing two Implies)
    if isinstance(f, Iff):
        return ('alpha', [Implies(f.left, f.right), Implies(f.right, f.left)])
    # NOT IFF => alpha: ~(A<->B) => (A & ~B) | (~A & B) -> that's beta (branching)
    if isinstance(f, Not) and isinstance(f.sub, Iff):
        a,b = f.sub.left, f.sub.right
        # two branches: [A, ~B] or [~A, B]
        return ('beta', [[a, Not(b)], [Not(a), b]])
    # NOT AND => beta: ~(A & B) => ~A | ~B
    if isinstance(f, Not) and isinstance(f.sub, And):
        return ('beta', [[Not(f.sub.left)], [Not(f.sub.right)]])
    # OR => beta
    if isinstance(f, Or):
        return ('beta', [[f.left], [f.right]])
    # IMPLIES => beta: A->B is ~A | B
    if isinstance(f, Implies):
        return ('beta', [[Not(f.left)], [f.right]])
    # NOT IMPLIES and others handled above
    # NOT Var handled as literal
    # If reaches here, fallback: treat as literal to avoid infinite loop
    return ('literal', [f])

class Branch:
    def __init__(self, formulas=None):
        self.formulas = list(formulas) if formulas else []
        self.closed = False
    def copy_with(self, adds):
        b = Branch(self.formulas.copy())
        b.formulas.extend(adds)
        return b
    def contains_contradiction(self):
        
        pos = set()
        neg = set()
        for f in self.formulas:
            if isinstance(f, Var): pos.add(f.name)
            elif isinstance(f, Not) and isinstance(f.sub, Var): neg.add(f.sub.name)
        return len(pos & neg) > 0

def tableau_prove(formula):
   
    start = Not(formula)
    root_branch = Branch([start])
    branches = [root_branch]
    steps = []  
    while branches:
        branch = branches.pop()
        if branch.contains_contradiction():
            branch.closed = True
            steps.append(("close", branch))
            continue
        
        non_lit = None
        for f in branch.formulas:
            if not is_literal(f):
                non_lit = f
                break
        if non_lit is None:
          
            steps.append(("open", branch))
            return {
                'valid': False,
                'countermodel': extract_model(branch),
                'open_branch': branch.formulas,
                'steps': steps
            }
        
        kind, payload = expand_formula(non_lit)
        steps.append(("expand", non_lit, kind, payload))
        
        branch.formulas.remove(non_lit)
        if kind == 'alpha':
           
            branch.formulas.extend(payload)
            branches.append(branch)
        elif kind == 'beta':
            
            for alt in payload:
                newb = Branch(branch.formulas.copy())
                newb.formulas.extend(alt)
                branches.append(newb)
        elif kind == 'literal':
          
            branches.append(branch)
    
    return {'valid': True, 'steps': steps}

def extract_model(branch):
    """
    From an open branch, construct a propositional valuation: variables assigned True if appear as Var, False if appear as Not(Var).
    If variable appears neither, it's free; we leave as None.
    """
    val = {}
    for f in branch.formulas:
        if isinstance(f, Var):
            val[f.name] = True
        elif isinstance(f, Not) and isinstance(f.sub, Var):
    
            val[f.sub.name] = False
    return val

if __name__ == "__main__":
    examples = [
        ("Contraposição", "(p -> q) -> (~q -> ~p)"),
        ("Não-tautologia", "p -> q"),
        ("Distribuição (teste)", "((p & (p -> q)) -> q)"), 
        ("Bicondicional", "(p <-> q) -> ( (p -> q) & (q -> p) )"),
        ("Exemplo 5", "(p & q) -> p")
    ]
    for name, s in examples:
        print("===")
        print(name, ":", s)
        try:
            ast = parse(s)
        except Exception as e:
            print("Parse error:", e); continue
        res = tableau_prove(ast)
        if res['valid']:
            print("Resultado: VÁLIDA (tautologia)")
        else:
            print("Resultado: INVÁLIDA")
            print("Contra-exemplo (atribuições que satisfazem ¬φ):", res['countermodel'])
            print("Ramo aberto fórmulas:", res['open_branch'])
        print()
