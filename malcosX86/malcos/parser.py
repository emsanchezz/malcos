from pyparsing import Keyword, Word, nums, oneOf, Suppress, Literal, Forward, hexnums, Combine, White

LBRACE, RBRACE = map(Suppress, "()")

IF = Keyword('IF')
BOOL = Keyword('BOOL')
EQ = Keyword('EQ')
AND = Keyword('AND')
NOT = Keyword('NOT')
OR = Keyword('OR')

BS = Keyword('BS')
OPCODE = Keyword('OPCODE')
OPERAND = Keyword('OPERAND')
OPERAND_TYPE = Keyword('OPERAND-TYPE')
OPERAND_ACCESS = Keyword('OPERAND-ACCESS')
OPERAND_VALUE = Keyword('OPERAND-VALUE')
POST_OPERAND_VALUE = Keyword('POST-OPERAND-VALUE')
OPERAND_CLASS = Keyword('OPERAND-CLASS')
SLIDE = Keyword('SLIDE')
REG = Keyword('REG')
POST_REG = Keyword('POST-REG')
PC = Keyword('PC')

boolval = oneOf("#t #f True False")
regval = Word(nums)
opval = Word(nums)
bv_val = Combine(LBRACE + Literal('bv') + White() + Literal('#x') + Word(hexnums) + White() + Word(nums) + RBRACE)

# Class definitions for each node in the AST.
class Node(object):
    def __init__(self, tokens):
        self._tokens = tokens

class Bool(Node):
    val: bool

    def __init__(self, tokens):
        super().__init__(tokens)
        # Parse the literal into a real bool: '#f'/'False' are non-empty strings, hence truthy
        self.val = tokens[0] in ('#t', 'True')
    def __str__(self) -> str:
        return "True" if self.val else "False"

    
class Pc(Node):
    keyword: str

    def __init__(self, tokens):
        super().__init__(tokens)
        self.keyword = tokens[0]
    
    def __str__(self) -> str:
        return self.keyword
    
class Bs(Node):
    keyword: str
    val: regval | bv_val

    def __init__(self, tokens):
        self.keyword = tokens[0]
        self.val = tokens[1] if len(tokens) > 1 else None
        self.bitstring = tokens[2:] if len(tokens) > 2 else None

    def __str__(self) -> str:
        if self.val is None:
            return f"{self.keyword}"
        if self.bitstring is not None:
            val_str = ' '.join(str(item) for item in self.bitstring)
            return f"({self.keyword} {self.val} {val_str}))"
        # Wrap a bv value in parens if we have a BS.
        if self.keyword == 'BS':
            return f"({self.keyword} ({self.val}))"
        return f"({self.keyword} {self.val})"

class Pred(Node):
    keyword: str
    val: list

    def __init__(self, tokens):
        self.keyword = tokens[0]
        self.val = tokens[1:]

    def __str__(self) -> str:
        val_str = ' '.join(str(item) for item in self.val)
        return f"({self.keyword} {val_str})"

class Expr(Node):
    keyword: str
    pred: Pred
    bs: Bs

    def __init__(self, tokens):
        self.keyword = tokens[0]
        self.pred = tokens[1]
        self.bs = tokens[2]

    def __str__(self) -> str:
        return f"({self.keyword} {self.pred} {self.bs})"
    
# Functions for building the grammar.
def build_pred_expr():
    bs = build_bs_expr()
    pred = Forward()
    pred_expr = (
        BOOL + boolval |
        EQ + bs + bs |
        AND + pred + pred |
        NOT + pred |
        OR + pred + pred
    )
    boolval.setParseAction(Bool)
    pred << (LBRACE + pred_expr + RBRACE)
    pred.setParseAction(Pred)
    return pred

def build_bs_expr():
    bs = Forward()
    slide_expr = Suppress(White()) + Word(nums) + Suppress(White()) + Word(nums) + Suppress(White()) + bs
    slide_expr_op = Suppress(White()) + OPERAND_VALUE + Suppress(White()) + opval
    bs_expr = (
        LBRACE + BS + bv_val + RBRACE |
        LBRACE + REG + regval + RBRACE |
        LBRACE + POST_REG + regval + RBRACE |
        LBRACE + SLIDE + slide_expr + RBRACE |
        LBRACE + SLIDE + slide_expr_op + RBRACE |
        LBRACE + OPERAND + opval + RBRACE |
        LBRACE + OPERAND_TYPE + opval + RBRACE |
        LBRACE + OPERAND_ACCESS + opval + RBRACE |
        LBRACE + OPERAND_VALUE + opval + RBRACE |
        LBRACE + POST_OPERAND_VALUE + opval + RBRACE |
        LBRACE + OPERAND_CLASS + opval + RBRACE |
        LBRACE + OPCODE + opval + RBRACE |
        PC
    )
    bs << (bs_expr)
    bs.setParseAction(Bs)
    return bs

def build_expr():
    pred = build_pred_expr()
    bs = build_bs_expr()

    expr = (
        LBRACE + IF + pred + bs + RBRACE
    ).setParseAction(Expr)

    return expr

# Parser class we call from the main program. 
class Parser:

    def __init__(self) -> None:
        pass

    def parse(self, cexpr):
        expr = build_expr()
        e = expr.parseString(cexpr)
        return e[0]
