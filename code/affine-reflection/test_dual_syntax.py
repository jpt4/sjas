"""Acceptance tests for a fixed BCKI comparator on dual syntax encodings."""
import unittest
from itertools import product

from machine import Atom, I, K, app
from dual_syntax import (
    Leaf, Node, TypeCode, TYPE_ARITIES, TRUE, FALSE, EQUAL,
    positive, negative, encode, decode, type_tree, tree_type, evaluate, pure,
)


class DualSyntaxTests(unittest.TestCase):
    def test_target_is_only_bcki(self):
        tree = Node(Leaf(False), Node(Leaf(True), Leaf(False)))
        for term in (TRUE, FALSE, EQUAL, positive(tree), negative(tree), encode(tree)):
            self.assertTrue(pure(term))
        self.assertFalse(pure(Atom('check')))
        # Normalization also reaches an argument of an unsaturated combinator.
        self.assertEqual(evaluate(app(K, app(I, K))).term, app(K, K))

    def test_equal_and_unequal_leaves(self):
        for a, b in product((False, True), repeat=2):
            self.assertEqual(evaluate(app(EQUAL, encode(Leaf(a)), encode(Leaf(b)))).term,
                             TRUE if a == b else FALSE)

    def test_all_binary_trees_through_two_internal_nodes(self):
        levels = [[Leaf(False), Leaf(True)]]
        for n in range(1, 3):
            levels.append([Node(a, b) for i in range(n)
                           for a in levels[i] for b in levels[n-1-i]])
        trees = sum(levels, [])
        self.assertEqual(len(trees), 22)
        for tree in trees:
            self.assertEqual(decode(encode(tree)), tree)
        for a, b in product(trees, repeat=2):
            self.assertEqual(evaluate(app(EQUAL, encode(a), encode(b))).term,
                             TRUE if a == b else FALSE)

    def test_deep_equal_and_deep_mismatch(self):
        a, b = Leaf(False), Leaf(True)
        for _ in range(24):
            a, b = Node(Leaf(True), a), Node(Leaf(True), b)
        self.assertEqual(evaluate(app(EQUAL, encode(a), encode(a))).term, TRUE)
        self.assertEqual(evaluate(app(EQUAL, encode(a), encode(b))).term, FALSE)

    def test_all_type_constructors_round_trip(self):
        unit = TypeCode('unit')
        for tag, arity in TYPE_ARITIES.items():
            value = TypeCode(tag, (unit,) * arity)
            self.assertEqual(tree_type(type_tree(value)), value)
        self.assertIsNone(tree_type(Leaf(False)))
        with self.assertRaises(ValueError):
            type_tree(TypeCode('arr', (unit,)))

    def test_type_equality_across_shapes(self):
        atoms = [TypeCode(tag) for tag, arity in TYPE_ARITIES.items() if arity == 0]
        types = atoms + [TypeCode(tag, (atoms[1],) * arity)
                         for tag, arity in TYPE_ARITIES.items() if arity]
        for a, b in product(types, repeat=2):
            result = evaluate(app(EQUAL, encode(type_tree(a)), encode(type_tree(b))))
            self.assertEqual(result.term, TRUE if a == b else FALSE)
            self.assertLess(result.steps, result.initial_nodes)

    def test_syntax_encoder_does_not_compare_or_normalize(self):
        # Encoding succeeds with the public execution entrypoint disabled. There is
        # no second operand for it to compare against or result to cache.
        import dual_syntax
        from unittest.mock import patch
        with patch.object(dual_syntax, 'evaluate', side_effect=AssertionError('executed')):
            self.assertTrue(pure(encode(Node(Leaf(False), Leaf(True)))))

    def test_mixed_views_are_not_canonical_inputs(self):
        from dual_syntax import PAIR
        mixed = app(PAIR, positive(Leaf(False)), negative(Leaf(True)))
        # The program trusts its negative view. A caller supplying arbitrary
        # BCKI pairs must not mistake this for validation of view consistency.
        self.assertEqual(decode(mixed), Leaf(False))
        self.assertEqual(evaluate(app(EQUAL, mixed, encode(Leaf(True)))).term, TRUE)

    def test_reject_malformed_type_serializations_and_nonpure_execution(self):
        from dual_syntax import PAIR, POS_NODE
        self.assertIsNone(decode(None))
        self.assertIsNone(decode(app(PAIR, Atom('unknown'), TRUE)))
        self.assertIsNone(decode(app(PAIR, app(POS_NODE, positive(Leaf(False)),
                                              Atom('unknown')), TRUE)))
        with self.assertRaises(ValueError):
            type_tree(TypeCode('unknown'))
        with self.assertRaises(ValueError):
            evaluate(Atom('check'))
        with self.assertRaises(ValueError):
            positive(None)
        with self.assertRaises(ValueError):
            negative(None)
        # Invalid tag shape, tag beyond the ten constructors, atomic payload,
        # arrow payload, and a malformed recursively encoded box child.
        tag = Leaf(False)
        tags = [tag]
        for _ in range(10):
            tag = Node(Leaf(True), tag)
            tags.append(tag)
        for tree in (Node(Leaf(True), Leaf(False)),
                     Node(tags[10], Leaf(False)),
                     Node(tags[0], Leaf(True)),
                     Node(tags[7], Leaf(False)),
                     Node(tags[8], Leaf(True))):
            self.assertIsNone(tree_type(tree))


if __name__ == '__main__':
    unittest.main()
