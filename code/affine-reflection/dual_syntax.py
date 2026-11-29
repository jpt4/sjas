"""Dual finite-tree syntax in pure, untyped BCKI (ADR-0012).

A tree is represented by a positive Scott constructor view and a negative
pattern-matching view. The latter is executable code specialized to syntax,
not an ordinary passive tree. Neither view depends on the comparison partner.
All constructors and EQUAL are fixed affine programs compiled once. Encoding
only assembles those programs, without reduction, inference, or equality.

This is a syntax-equality component, NOT a self-hosted type checker. In
particular, the two views are not assigned one common simple type for every
input size. The original raw machine and its primitive checker are unchanged.
"""
from dataclasses import dataclass

from machine import Atom, App, Var, I, K, B, C, app, abstract


@dataclass(frozen=True)
class Leaf:
    bit: bool


@dataclass(frozen=True)
class Node:
    left: object
    right: object


def _lam(names, body):
    """Construction-time affine bracket abstraction, never an object opcode."""
    for name in reversed(names.split()):
        body = abstract(name, body)
    return body


# Standard Church booleans, conjunction, and continuation pair. Every bound
# variable occurs at most once; duplicated constants are finite source text.
TRUE, FALSE = K, app(K, I)
p, q, n, f, t, a, b, x, l, r, k = map(Var, 'p q n f t a b x l r k'.split())
AND = _lam('p q', app(p, q, FALSE))
PAIR = _lam('p n k', app(k, p, n))
POS_FALSE = _lam('f t n', f)
POS_TRUE = _lam('f t n', t)
POS_NODE = _lam('l r f t n', app(n, l, r))
NEG_FALSE = _lam('x', app(x, TRUE, FALSE, _lam('a b', FALSE)))
NEG_TRUE = _lam('x', app(x, FALSE, TRUE, _lam('a b', FALSE)))
NEG_NODE = _lam('l r x', app(x, FALSE, FALSE,
                            _lam('p q', app(AND, app(l, p), app(r, q)))))
# Select only the first operand's negative and second operand's positive
# view. Unused views are erased by K during ordinary BCKI execution.
EQUAL = _lam('a b', app(a, _lam('p n', app(b, _lam('q f', app(n, q))))))


def positive(tree):
    """Assemble a Scott view using fixed constructor programs."""
    match tree:
        case Leaf(False):
            return POS_FALSE
        case Leaf(True):
            return POS_TRUE
        case Node(left, right):
            return app(POS_NODE, positive(left), positive(right))
    raise ValueError('not a binary syntax tree')


def negative(tree):
    """Assemble its structural matcher; no compared tree is available here."""
    match tree:
        case Leaf(False):
            return NEG_FALSE
        case Leaf(True):
            return NEG_TRUE
        case Node(left, right):
            return app(NEG_NODE, negative(left), negative(right))
    raise ValueError('not a binary syntax tree')


def encode(tree):
    """A finite pair of complementary views, built without normalization."""
    return app(PAIR, positive(tree), negative(tree))


def _view_tree(term):
    """Invert the unreduced positive constructor view by syntax inspection."""
    if term == POS_FALSE:
        return Leaf(False)
    if term == POS_TRUE:
        return Leaf(True)
    match term:
        case App(App(ctor, l), r) if ctor == POS_NODE:
            left, right = _view_tree(l), _view_tree(r)
            return Node(left, right) if left is not None and right is not None else None
    return None


def decode(term):
    """A left inverse on canonical encodings, not a view-consistency checker.

    This metatheoretic helper is never used by encode or the object program.
    A mixed pair may decode while its negative view answers incorrectly.
    """
    match term:
        case App(App(ctor, p), _) if ctor == PAIR:
            return _view_tree(p)
    return None


@dataclass(frozen=True)
class TypeCode:
    """All ten constructors of RawMachine.Ty, using its constructor names."""
    tag: str
    args: tuple = ()


TYPE_ARITIES = dict(bot=0, unit=0, g=0, raw=0, typeCode=0, bool=0,
                   opposed=0, arr=2, box=1, option=1)
_TAGS = tuple(TYPE_ARITIES)


def _tag_tree(index):
    out = Leaf(False)
    for _ in range(index):
        out = Node(Leaf(True), out)
    return out


def type_tree(code):
    """Injective, structural binary-tree serialization, without type checks."""
    if not isinstance(code, TypeCode) or code.tag not in TYPE_ARITIES:
        raise ValueError('unknown type constructor')
    arity = TYPE_ARITIES[code.tag]
    if len(code.args) != arity:
        raise ValueError('wrong type constructor arity')
    children = tuple(type_tree(child) for child in code.args)
    payload = (Leaf(False) if arity == 0 else children[0] if arity == 1
               else Node(*children))
    return Node(_tag_tree(_TAGS.index(code.tag)), payload)


def tree_type(tree):
    """Partial inverse; reject malformed tags and constructor payloads."""
    if not isinstance(tree, Node):
        return None
    tag, index = tree.left, 0
    while isinstance(tag, Node) and tag.left == Leaf(True):
        tag, index = tag.right, index + 1
    if tag != Leaf(False) or index >= len(_TAGS):
        return None
    name = _TAGS[index]
    arity = TYPE_ARITIES[name]
    if arity == 0:
        return TypeCode(name) if tree.right == Leaf(False) else None
    if arity == 2 and not isinstance(tree.right, Node):
        return None
    children = ((tree.right,) if arity == 1 else
                (tree.right.left, tree.right.right))
    decoded = tuple(tree_type(child) for child in children)
    return TypeCode(name, decoded) if all(c is not None for c in decoded) else None


def pure(term):
    """Iteratively inspect every target node, including unused pair views."""
    pending = [term]
    while pending:
        node = pending.pop()
        if isinstance(node, App):
            pending.extend((node.fn, node.arg))
        elif not isinstance(node, Atom) or node.name not in ('B', 'C', 'K', 'I'):
            return False
    return True


def _nodes(term):
    count, pending = 0, [term]
    while pending:
        node = pending.pop()
        count += 1
        if isinstance(node, App):
            pending.extend((node.fn, node.arg))
    return count


def _step(term):
    """One leftmost-outermost step of exactly the four BCKI rules."""
    match term:
        case App(Atom('I'), x):
            return x
        case App(App(Atom('K'), x), _):
            return x
        case App(App(App(Atom('B'), f), g), x):
            return app(f, app(g, x))
        case App(App(App(Atom('C'), f), x), y):
            return app(f, y, x)
        case App(f, x):
            left = _step(f)
            if left is not None:
                return App(left, x)
            right = _step(x)
            if right is not None:
                return App(f, right)
    return None


@dataclass(frozen=True)
class Evaluation:
    term: object
    steps: int
    initial_nodes: int


def evaluate(term):
    """Normalize pure BCKI; the bound comes from syntax, not a fuel oracle.

    Each rule strictly reduces the finite tree size. Counting each duplicate
    occurrence separately is essential, even when the Python host shares an
    immutable object. No reflective machine rules or host checker are called.
    """
    if not pure(term):
        raise ValueError('execution accepts only BCKI and application')
    initial_nodes = _nodes(term)
    for steps in range(initial_nodes):
        next_term = _step(term)
        if next_term is None:
            return Evaluation(term, steps, initial_nodes)
        term = next_term
    raise AssertionError('BCKI syntax-decrease bound was violated')
