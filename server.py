#!/usr/bin/env python3
"""Local ruleset editor. Run: python3 server.py, then open http://localhost:8765/"""

import os
import json
import yaml
from http.server import HTTPServer, BaseHTTPRequestHandler
from urllib.parse import urlparse

PORT = 8765
RULESETS_DIR = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'rulesets')

# ── Rule catalogue ─────────────────────────────────────────────────────────────
# Each entry: id, section ('expression_rules'|'statement_rules'), desc, before, after

RULE_CATALOG = [
    # ── Expression rules ──────────────────────────────────────────────────────
    dict(id='ruleE2', section='expression_rules',
         desc='Replace a bare `input` variable reference with an `input()` call.',
         before='x = input', after='x = input()'),
    dict(id='ruleE3', section='expression_rules',
         desc='Replace `float(e)` with `int(e)`.',
         before='x = float(input())', after='x = int(input())'),
    dict(id='ruleE6', section='expression_rules',
         desc='Replace a string literal with the nearest expected string (by edit distance). Parameterised by the list of expected strings.',
         before='print("De opervlakte is")', after='print("De oppervlakte is")'),
    dict(id='ruleE6b', section='expression_rules',
         desc='Extend `"partial" + e` by appending a space so the string grows closer to the expected value.',
         before='"De oppervlakte" + x', after='"De oppervlakte " + x'),
    dict(id='ruleE6c', section='expression_rules',
         desc='Drop a trailing string literal from `e + "string"`, keeping only `e`.',
         before='l + "Wat is de lengte?"', after='l'),
    dict(id='ruleE6d', section='expression_rules',
         desc='Wrap a variable in `str()` when added to a string literal: `"s" + v` → `"s" + str(v)`.',
         before='"Wat is de lengte?" + l', after='"Wat is de lengte?" + str(l)'),
    dict(id='ruleE6e', section='expression_rules',
         desc='Wrap a product in `str()` when added to a string literal: `"s" + a*b` → `"s" + str(a*b)`.',
         before='"De oppervlakte is" + l * b', after='"De oppervlakte is" + str(l * b)'),
    dict(id='ruleE6f', section='expression_rules',
         desc='Extend a partial suffix string in `e + "partial"` by prepending a space.',
         before='x + "lopen."', after='x + " lopen."'),
    dict(id='ruleE6g', section='expression_rules',
         desc='Replace `int(e)` with `str(e)` when added to a string literal.',
         before='"Wat is de lengte?" + int(l)', after='"Wat is de lengte?" + str(l)'),
    dict(id='ruleE7', section='expression_rules',
         desc='Replace attribute access `x.y` with multiplication `x * y`.',
         before='l.b', after='l * b'),
    dict(id='ruleE8', section='expression_rules',
         desc='Replace a call to an unknown function with a call to the nearest built-in name (`input`, `int`, `str`, `print`).',
         before='invoer()', after='input()'),
    dict(id='ruleE9', section='expression_rules',
         desc='Replace `int(print(e))` with `int(input(e))`.',
         before='x = int(print("Geef een getal"))', after='x = int(input("Geef een getal"))'),
    dict(id='ruleE10', section='expression_rules',
         desc='Fold `input(print(e))` to `input(e)`, merging the prompt into `input`.',
         before='x = input(print("Geef een getal"))', after='x = input("Geef een getal")'),
    dict(id='ruleE10b', section='expression_rules',
         desc='Replace bare `input()` with `input(prompt)` using an expected prompt string.',
         before='x = int(input())', after='x = int(input("Wat is de lengte?"))'),
    dict(id='ruleE10c', section='expression_rules',
         desc='Replace the string argument of `input("wrong prompt")` with the nearest expected prompt (by edit distance). Parameterised by the list of expected prompt strings.',
         before='x = int(input("Wat is de lengt?"))', after='x = int(input("Wat is de lengte?"))'),
    dict(id='ruleE10d', section='expression_rules',
         desc='Replace the string argument of `print("wrong string")` with the nearest expected string (by edit distance). Parameterised by the list of expected strings.',
         before='print("De opervlakte is")', after='print("De oppervlakte is")'),
    dict(id='ruleE11', section='expression_rules',
         desc='Replace `str(e)` with `int(e)`.',
         before='x = str(input())', after='x = int(input())'),
    dict(id='ruleE13a', section='expression_rules',
         desc='Fix a wrong two-variable formula inside `print(…)` to `x * y` (assignment 1: area).',
         before='print(str(l + b))', after='print(str(l * b))'),
    dict(id='ruleE13b', section='expression_rules',
         desc='Fix a wrong two-variable formula inside `str(…)` to `x * y` (assignment 1: area).',
         before='str(l + b)', after='str(l * b)'),
    dict(id='ruleE13c', section='expression_rules',
         desc='Fix a wrong single-variable formula inside `str(…)` to `10 + x // 2` (assignment 3: distance).',
         before='str(n * 2)', after='str(10 + n // 2)'),
    dict(id='ruleE13d', section='expression_rules',
         desc='Fix the middle argument of a three-arg `print(…)` to `10 + x // 2` (assignment 3: distance).',
         before='print("Je moet", n * 2, "lengtes lopen.")',
         after='print("Je moet", 10 + n // 2, "lengtes lopen.")'),
    dict(id='ruleE13e', section='expression_rules',
         desc='Fix a wrong two-variable formula inside `str(…)` to `2 * (x + y)` (assignment 2: perimeter).',
         before='str(l * b)', after='str(2 * (l + b))'),
    dict(id='ruleE13f', section='expression_rules',
         desc='Fix a wrong two-variable formula inside `print(…)` to `2 * (x + y)` (assignment 2: perimeter).',
         before='print(str(l * b))', after='print(str(2 * (l + b)))'),
    dict(id='ruleE14', section='expression_rules',
         desc='Unwrap a single-element tuple `(e,)` to just `e`.',
         before='x = (lengte,)', after='x = lengte'),
    dict(id='ruleE15', section='expression_rules',
         desc='Convert a two-string tuple `("a", "b")` to the float `a.b` (Dutch decimal: `(3, 14)` → `3.14`).',
         before='x = (3, 14)', after='x = 3.14'),
    dict(id='ruleE16', section='expression_rules',
         desc='Flatten `(print(args), e)` into a single `print(args, e)` call.',
         before='(print("label"), x)', after='print("label", x)'),
    dict(id='ruleE17', section='expression_rules',
         desc='Convert any tuple `(e1, e2, …)` into a `print(e1, e2, …)` call.',
         before='(lengte, breedte)', after='print(lengte, breedte)'),
    dict(id='ruleE18', section='expression_rules',
         desc='Replace an undefined variable name with the nearest defined variable (by edit distance).',
         before='print(legnte)', after='print(lengte)'),
    dict(id='ruleE19', section='expression_rules',
         desc='Replace a string literal that matches a defined variable name with the variable itself.',
         before='print("lengte")', after='print(lengte)'),
    dict(id='ruleE20a', section='expression_rules',
         desc='Split a concatenated variable name `"xy"` into `x * y` when both sub-names are in scope.',
         before='lb', after='l * b'),
    dict(id='ruleE20b', section='expression_rules',
         desc='Split `"axb"` (with literal `x` separator) into `a * b` when both sub-names are in scope.',
         before='lxb', after='l * b'),
    dict(id='ruleE21', section='expression_rules',
         desc='Replace regular division `a / b` with integer division `a // b`.',
         before='n / 2', after='n // 2'),
    dict(id='ruleE21a', section='expression_rules',
         desc='Replace regular division `a / b` with modulo `a % b`.',
         before='n / 2', after='n % 2'),
    dict(id='ruleE21b', section='expression_rules',
         desc='Replace integer division `a // b` with modulo `a % b`.',
         before='n // 2', after='n % 2'),
    dict(id='ruleE21c', section='expression_rules',
         desc='Replace `a <= b` with `a == b`.',
         before='n <= 0', after='n == 0'),
    dict(id='ruleE21d', section='expression_rules',
         desc='Replace `a != b` with `a == b`.',
         before='n != 0', after='n == 0'),
    dict(id='ruleE21e', section='expression_rules',
         desc='Replace `a < b` with `a >= b`.',
         before='n < 0', after='n >= 0'),
    dict(id='ruleE21f', section='expression_rules',
         desc='Replace `a > b` with `a >= b`.',
         before='n > 0', after='n >= 0'),
    dict(id='ruleE21g', section='expression_rules',
         desc='Replace `a <= b` with `a >= b`.',
         before='n <= 0', after='n >= 0'),
    dict(id='ruleE21h', section='expression_rules',
         desc='Replace `a or b` with `a and b`.',
         before='a or b', after='a and b'),
    dict(id='ruleE21i', section='expression_rules',
         desc='Replace `a > b` with `a < b`.',
         before='n > 0', after='n < 0'),
    dict(id='ruleE21j', section='expression_rules',
         desc='Replace `a < b` with `a > b`.',
         before='n < 0', after='n > 0'),
    dict(id='ruleE21k', section='expression_rules',
         desc='Replace `a >= b` with `a > b`.',
         before='n >= 0', after='n > 0'),
    dict(id='ruleE21l', section='expression_rules',
         desc='Replace `a <= b` with `a < b`.',
         before='n <= 0', after='n < 0'),
    dict(id='ruleE21m', section='expression_rules',
         desc='Replace `a >= b` with `a <= b`.',
         before='n >= 0', after='n <= 0'),
    dict(id='ruleE21n', section='expression_rules',
         desc='Replace `a < b` with `a <= b`.',
         before='n < 0', after='n <= 0'),
    dict(id='ruleE21o', section='expression_rules',
         desc='Replace `a > b` with `a <= b`.',
         before='n > 0', after='n <= 0'),
    dict(id='ruleE21p', section='expression_rules',
         desc='Replace `a == b` with `a != b`.',
         before='n == 0', after='n != 0'),
    dict(id='ruleE21q', section='expression_rules',
         desc='Replace the bitwise-and operator `a & b` with the logical operator `a and b`.',
         before='x & y', after='x and y'),
    dict(id='ruleE32', section='expression_rules',
         desc='Replace `x > n` (n ≠ 0) with `x > 0`.',
         before='x > 2', after='x > 0'),
    dict(id='ruleE33', section='expression_rules',
         desc='Replace `x < n` (n ≠ 0) with `x < 0`.',
         before='x < 2', after='x < 0'),
    dict(id='ruleE34', section='expression_rules',
         desc='Replace `x <= n` (n ≠ -1) with `x <= -1`.',
         before='x <= 0', after='x <= -1'),
    dict(id='ruleE34b', section='expression_rules',
         desc='Replace `x <= n` (n ≠ 10) with `x <= 10`.',
         before='x <= 0', after='x <= 10'),
    dict(id='ruleE35', section='expression_rules',
         desc='Replace `x >= n` (n ≠ 1) with `x >= 1`.',
         before='x >= 0', after='x >= 1'),
    dict(id='ruleE36', section='expression_rules',
         desc='Replace a complex boolean condition on a single variable with a simple sign comparison.',
         before='x % 2 == 0', after='x > 0'),
    dict(id='ruleE37', section='expression_rules',
         desc='Replace `e1 == e2` with `e1 > e2`.',
         before='x == 0', after='x > 0'),
    dict(id='ruleE38', section='expression_rules',
         desc='Drop a string literal prefix in concatenation: `"s" + e` → `e`.',
         before='"label" + x', after='x'),
    dict(id='ruleE38b', section='expression_rules',
         desc='Drop the first argument of `print` when it is a string literal.',
         before='print("label", x)', after='print(x)'),
    dict(id='ruleE38c', section='expression_rules',
         desc='Drop the last argument of `print` when it is a string literal.',
         before='print(x, "label")', after='print(x)'),
    dict(id='ruleE38d', section='expression_rules',
         desc='Remove redundant `int` wrapping inside `print`: `print(int(e))` → `print(e)`.',
         before='print(int(x))', after='print(x)'),
    dict(id='ruleE38e', section='expression_rules',
         desc='Remove redundant `float` wrapping inside `print`: `print(float(e))` → `print(e)`.',
         before='print(float(x))', after='print(x)'),
    dict(id='ruleE39', section='expression_rules',
         desc='Replace `x >= 25` with `x >= 5`.',
         before='x >= 25', after='x >= 5'),
    dict(id='ruleE39b', section='expression_rules',
         desc='Replace `x >= 30` with `x >= 3`.',
         before='x >= 30', after='x >= 3'),
    dict(id='ruleE39c', section='expression_rules',
         desc='Replace `print()` with `print("hittegolf")`.',
         before='print()', after='print("hittegolf")'),
    dict(id='ruleE40', section='expression_rules',
         desc='Replace `warm >= n` (n ≠ 5) with `warm >= 5`.',
         before='warm >= 20', after='warm >= 5'),
    dict(id='ruleE41', section='expression_rules',
         desc='Replace `heet >= n` (n ≠ 3) with `heet >= 3`.',
         before='heet >= 10', after='heet >= 3'),
    dict(id='ruleE22', section='expression_rules',
         desc='Replace `input(input(e))` with `int(input(e))`.',
         before='input(input("Prompt"))', after='int(input("Prompt"))'),
    dict(id='ruleE22b', section='expression_rules',
         desc='Replace `input(input())` with `int(input())`.',
         before='input(input())', after='int(input())'),
    dict(id='ruleE23', section='expression_rules',
         desc='Swap `input(int(e))` to `int(input(e))`.',
         before='input(int(x))', after='int(input(x))'),
    dict(id='ruleE23b', section='expression_rules',
         desc='Swap `input(int())` to `int(input())`.',
         before='input(int())', after='int(input())'),
    dict(id='ruleE23c', section='expression_rules',
         desc='Replace `input(int)` (passing the function) with `int(input())`.',
         before='input(int)', after='int(input())'),
    dict(id='ruleE23d', section='expression_rules',
         desc='Replace `int(str())` with `int(input())`.',
         before='int(str())', after='int(input())'),
    dict(id='ruleE23e', section='expression_rules',
         desc='Replace `str(print())` with `int(input())`.',
         before='str(print())', after='int(input())'),
    dict(id='ruleE24', section='expression_rules',
         desc='Flatten `print(e1 + print(e2))` into `print(e1, e2)`.',
         before='print(prefix + print(x))', after='print(prefix, x)'),
    dict(id='ruleE25', section='expression_rules',
         desc='Merge `print(e1) + print(e2)` into a single `print(e1, e2)`.',
         before='print(x) + print(y)', after='print(x, y)'),
    dict(id='ruleE26', section='expression_rules',
         desc='Replace string repetition `"s" * e` with concatenation `"s" + e`.',
         before='"prefix" * x', after='"prefix" + x'),
    dict(id='ruleE27', section='expression_rules',
         desc='Drop any argument from `input(e)`, yielding `input()`.',
         before='input("Geef een getal")', after='input()'),
    dict(id='ruleE27b', section='expression_rules',
         desc='Replace `int(literal)` with `int(input())`.',
         before='int(5)', after='int(input())'),
    dict(id='ruleE28', section='expression_rules',
         desc='Turn a bare `e % 2` into the boolean expression `e % 2 == 0`.',
         before='getal % 2', after='getal % 2 == 0'),
    dict(id='ruleE29', section='expression_rules',
         desc='Remove the variable from `print(var, "string")`, keeping only the string argument.',
         before='print(getal, "even")', after='print("even")'),
    dict(id='ruleE29b', section='expression_rules',
         desc='Drop all but the last argument from a multi-argument `print(…)` call.',
         before='print(getal, "even")', after='print("even")'),
    dict(id='ruleE30', section='expression_rules',
         desc='Replace `print(undefined_var)` with `print("varname")` using the variable\'s name.',
         before='print(getal)', after='print("getal")'),
    dict(id='ruleE31', section='expression_rules',
         desc='Replace the letter `O` (commonly confused with zero) with the integer `0`.',
         before='x = O', after='x = 0'),

    # ── Statement rules ───────────────────────────────────────────────────────
    dict(id='ruleS0', section='statement_rules',
         desc='Remove an assignment whose target is the name `print`.',
         before='print = 5', after='# (removed)'),
    dict(id='ruleS2', section='statement_rules',
         desc='Wrap the right-hand side of `x = input(…)` in `int(…)`.',
         before='x = input("Prompt")', after='x = int(input("Prompt"))'),
    dict(id='ruleS3', section='statement_rules',
         desc='Replace `print(var)` with `print("varname")`, using the variable\'s name as a string.',
         before='print(x)', after='print("x")'),
    dict(id='ruleS55', section='statement_rules',
         desc='Wrap `print(x)` in a condition that only prints when `x` is odd.',
         before='print(x)', after='if x % 2 != 0:\n    print(x)'),
    dict(id='ruleS58', section='statement_rules',
         desc='Replace a string-literal argument of `print` with any defined variable (unrelated to the string\'s content).',
         before='print("Hello")', after='print(x)'),
    dict(id='ruleS4a', section='statement_rules',
         desc='Replace `print(var)` with `print("prefix", var)`. Parameterised by the prefix string.',
         before='print(opp)', after='print("De oppervlakte is", opp)'),
    dict(id='ruleS4b', section='statement_rules',
         desc='Replace `print(a * b)` with `print("prefix", a * b)`. Parameterised by the prefix.',
         before='print(l * b)', after='print("De oppervlakte is", l * b)'),
    dict(id='ruleS4c', section='statement_rules',
         desc='Replace `print(var)` with `print("prefix", var, "suffix")`. Parameterised by prefix and suffix.',
         before='print(n)', after='print("Je moet", n, "lengtes lopen.")'),
    dict(id='ruleS4d', section='statement_rules',
         desc='Replace `print(a + b)` with `print("prefix", a + b, "suffix")`. Parameterised by prefix and suffix.',
         before='print(10 + n)', after='print("Je moet", 10 + n, "lengtes lopen.")'),
    dict(id='ruleS5', section='statement_rules',
         desc='Replace `x = print(e)` with `x = int(input(e))`.',
         before='x = print("Geef een getal")', after='x = int(input("Geef een getal"))'),
    dict(id='ruleS6a', section='statement_rules',
         desc='Merge `print(e1) + e2` (as expression-statement) into `print(e1 + e2)`.',
         before='print("prefix") + x', after='print("prefix" + x)'),
    dict(id='ruleS6b', section='statement_rules',
         desc='Remove a nested `print` from `print(e1 + print(e2))`, yielding `print(e1 + e2)`.',
         before='print(x + print(y))', after='print(x + y)'),
    dict(id='ruleS7a', section='statement_rules',
         desc='Turn a bare variable expression-statement into `print("prefix", var)`. Parameterised by prefix.',
         before='opp', after='print("De oppervlakte is", opp)'),
    dict(id='ruleS7b', section='statement_rules',
         desc='Turn a bare multiplication expression-statement into `print("prefix", a * b)`. Parameterised by prefix.',
         before='l * b', after='print("De oppervlakte is", l * b)'),
    dict(id='ruleS9', section='statement_rules',
         desc='Drop the last argument of a three-argument `print(e1, e2, e3)` expression-statement.',
         before='print("Je moet", n, "x")', after='print("Je moet", n)'),
    dict(id='ruleS9b', section='statement_rules',
         desc='Append a suffix string to a two-argument `print(e1, e2)` expression-statement. Parameterised by suffix.',
         before='print("Je moet", n)', after='print("Je moet", n, "lengtes lopen.")'),
    dict(id='ruleS10', section='statement_rules',
         desc='Remove a one-argument `print(e)` expression-statement (replace with `pass`).',
         before='print("Wat is de lengte?")', after='# (removed)'),
    dict(id='ruleS10b', section='statement_rules',
         desc='Remove a bare variable expression-statement (replace with `pass`).',
         before='x', after='# (removed)'),
    dict(id='ruleS11', section='statement_rules',
         desc='Fix a wrong two-variable assignment formula to `x * y` (assignment 1: area).',
         before='opp = l + b', after='opp = l * b'),
    dict(id='ruleS11b', section='statement_rules',
         desc='Fix a wrong two-variable assignment formula to `2 * (x + y)` (assignment 2: perimeter).',
         before='omtrek = l * b', after='omtrek = 2 * (l + b)'),
    dict(id='ruleS11c', section='statement_rules',
         desc='Fix a wrong single-variable assignment formula to `10 + x // 2` (assignment 3: distance).',
         before='afstand = n * 2', after='afstand = 10 + n // 2'),
    dict(id='ruleS11d', section='statement_rules',
         desc='Fix a wrong two-variable assignment formula to `a + b // 2`, choosing the variable order (assignment 3).',
         before='afstand = n + leeftijd', after='afstand = n + leeftijd // 2'),
    dict(id='ruleS12', section='statement_rules',
         desc='Replace annotation syntax `print: e` with a proper `print(e)` call.',
         before='print: opp', after='print(opp)'),
    dict(id='ruleS13', section='statement_rules',
         desc='Replace annotation syntax `var: e` with an assignment `var = e`.',
         before='opp: l * b', after='opp = l * b'),
    dict(id='ruleS14', section='statement_rules',
         desc='Replace `x = literal` with `x = int(input())` (literal should be read from input).',
         before='x = 5', after='x = int(input())'),
    dict(id='ruleS53', section='statement_rules',
         desc='Replace `x = int(input(e))` with the literal `x = 1`.',
         before='x = int(input("Geef een getal"))', after='x = 1'),
    dict(id='ruleS61', section='statement_rules',
         desc='Replace `x = int(input())` with the literal `x = 1`.',
         before='x = int(input())', after='x = 1'),
    dict(id='ruleS15a', section='statement_rules',
         desc='Replace `x == y` used as a statement with the assignment `x = y`.',
         before='opp == l * b', after='opp = l * b'),
    dict(id='ruleS15b', section='statement_rules',
         desc='Replace `y == x` used as a statement with the assignment `x = y` (flipped).',
         before='l * b == opp', after='opp = l * b'),
    dict(id='ruleS16', section='statement_rules',
         desc='Replace `input(args)` used as a statement with `print(args)`.',
         before='input("Wat is de lengte?")', after='print("Wat is de lengte?")'),
    dict(id='ruleS17', section='statement_rules',
         desc='Replace `x = print(e)` with `x = int(e)` in an assignment.',
         before='x = print(y)', after='x = int(y)'),
    dict(id='ruleS18', section='statement_rules',
         desc='Add a variable from the current scope to `print("string")`, choosing among defined variables.',
         before='print("Wat is de lengte?")', after='print("Wat is de lengte?", l)'),
    dict(id='ruleS19', section='statement_rules',
         desc='Turn `input(undef_var)` as a statement into `undef_var = int(input())`.',
         before='input(x)', after='x = int(input())'),
    dict(id='ruleS20', section='statement_rules',
         desc='Merge a nested if into an elif: `if c: … if-elif-else` → `if c: … elif … else`.',
         before='if a:\n  pass\n  if b:\n    s',
         after='if a:\n  pass\nelif b:\n  s'),
    dict(id='ruleS21', section='statement_rules',
         desc='Append a detached `if c: s` after a conditional block as a new guard.',
         before='if a % 2 == 0:\n  print("even")\nif True:\n  print("oneven")',
         after='if a % 2 == 0:\n  print("even")\nelif True:\n  print("oneven")'),
    dict(id='ruleS22', section='statement_rules',
         desc='Convert an else-body that starts with a logical condition into a separate elif guard.',
         before='if a:\n  s1\nelse:\n  if b or c:\n    s2',
         after='if a:\n  s1\nelif b:\n  s2\nelif c:\n  s2'),
    dict(id='ruleS23', section='statement_rules',
         desc='Turn a string literal used as a statement into a `print(…)` call.',
         before='"Geef een getal"', after='print("Geef een getal")'),
    dict(id='ruleS24', section='statement_rules',
         desc='Merge the statement after `if c: s1` into an else branch: `if c: s1; s2` → `if c: s1 else: s2`.',
         before='if c:\n  s1\ns2', after='if c:\n  s1\nelse:\n  s2'),
    dict(id='ruleS25', section='statement_rules',
         desc='Hoist the last statement of an if-body into a new else branch.',
         before='if c:\n  s1\n  s2', after='if c:\n  s1\nelse:\n  s2'),
    dict(id='ruleS54', section='statement_rules',
         desc='Hoist a trailing self-increment (`x += n`) out of an if-body entirely, as a statement following the if.',
         before='if c:\n  s\n  x += 1', after='if c:\n  s\nx += 1'),
    dict(id='ruleS60', section='statement_rules',
         desc='Swap a leading self-increment (`x += n`) and a following if-statement.',
         before='x += 1\nif c:\n    s', after='if c:\n    s\nx += 1'),
    dict(id='ruleS26', section='statement_rules',
         desc='Replace the first guard condition with `x % 2 == 0`, where x is the sole variable in scope.',
         before='if getal == 0:\n  print("even")', after='if getal % 2 == 0:\n  print("even")'),
    dict(id='ruleS27', section='statement_rules',
         desc='Convert a two-guard if/elif with no else into a single if/else.',
         before='if c1:\n  s1\nelif c2:\n  s2', after='if c1:\n  s1\nelse:\n  s2'),
    dict(id='ruleS28', section='statement_rules',
         desc='Add `else: print("oneven")` to a bare if-statement.',
         before='if getal % 2 == 0:\n  print("even")',
         after='if getal % 2 == 0:\n  print("even")\nelse:\n  print("oneven")'),
    dict(id='ruleS29', section='statement_rules',
         desc='Merge two consecutive if-statements into an if/else.',
         before='if c:\n  s1\nif d:\n  s2', after='if c:\n  s1\nelse:\n  s2'),
    dict(id='ruleS30', section='statement_rules',
         desc='Flatten `if c: s1 else: if d: s2` by dropping the inner condition.',
         before='if c:\n  s1\nelse:\n  if d:\n    s2', after='if c:\n  s1\nelse:\n  s2'),
    dict(id='ruleS31', section='statement_rules',
         desc='Replace a bare undefined variable as a statement with `print("varname")`.',
         before='oneven', after='print("oneven")'),
    dict(id='ruleS32', section='statement_rules',
         desc='Merge a bare `if` followed by an `if-else` (or `if-elif-else`) into a single `if-elif-else` chain.',
         before='if getal % 2 == 0:\n  print("even")\nif True:\n  print("oneven")\nelse:\n  pass',
         after='if getal % 2 == 0:\n  print("even")\nelif True:\n  print("oneven")\nelse:\n  pass'),
    dict(id='ruleS33', section='statement_rules',
         desc='Hoist a bare `if` at the end of an else-body into an elif, moving the preceding else statements into a new else.',
         before='if c1:\n  s1\nelse:\n  s2\n  if c2:\n    s3',
         after='if c1:\n  s1\nelif c2:\n  s3\nelse:\n  s2'),
    dict(id='ruleS34', section='statement_rules',
         desc='Hoist a bare `if` at the end of an if-body into an elif, keeping the else branch.',
         before='if c1:\n  s1\n  if c2:\n    s2\nelse:\n  s3',
         after='if c1:\n  s1\nelif c2:\n  s2\nelse:\n  s3'),
    dict(id='ruleS35', section='statement_rules',
         desc='Swap the order of two adjacent statements in the body of a while loop.',
         before='while x > 0:\n  x -= 1\n  print(x)',
         after='while x > 0:\n  print(x)\n  x -= 1'),
    dict(id='ruleS36', section='statement_rules',
         desc='Change `x = x + n` to `x = x - n`.',
         before='x = x + 1',
         after='x = x - 1'),
    dict(id='ruleS52', section='statement_rules',
         desc='Change `x = x - n` (x -= n) to `x = x + n` (x += n).',
         before='x = x - 1',
         after='x = x + 1'),
    dict(id='ruleS37', section='statement_rules',
         desc='Add a decrement of the loop variable to the end of a while loop body.',
         before='while x > 0:\n  print(x)',
         after='while x > 0:\n  print(x)\n  x = x - 1'),
    dict(id='ruleS59', section='statement_rules',
         desc='Add an increment of the loop variable to the end of a while loop body.',
         before='while x > 0:\n  print(x)',
         after='while x > 0:\n  print(x)\n  x = x + 1'),
    dict(id='ruleS57', section='statement_rules',
         desc='Replace a while-condition with a single variable x by `x <= 10`.',
         before='while x > 0:\n  print(x)',
         after='while x <= 10:\n  print(x)'),
    dict(id='ruleS38', section='statement_rules',
         desc='Replace an integer literal assignment `x = n` (n ≠ 10) with `x = 10`.',
         before='x = 5',
         after='x = 10'),
    dict(id='ruleS38b', section='statement_rules',
         desc='Replace an integer literal assignment `x = n` (n ≠ 1) with `x = 1`.',
         before='x = 5',
         after='x = 1'),
    dict(id='ruleS40', section='statement_rules',
         desc='Replace `x = -1` with `x = x - 1`.',
         before='x = -1',
         after='x = x - 1'),
    dict(id='ruleS41', section='statement_rules',
         desc='Replace `x = +1` (or `x = 1`) with `x = x + 1`.',
         before='x = +1',
         after='x = x + 1'),
    dict(id='ruleS42', section='statement_rules',
         desc='Add `print(x)` to the start of a while loop body, where x is the only variable in the condition.',
         before='while x > 0:\n  x = x - 1',
         after='while x > 0:\n  print(x)\n  x = x - 1'),
    dict(id='ruleS43', section='statement_rules',
         desc='Replace `print(x)` with `print(11 - x)`.',
         before='print(x)',
         after='print(11 - x)'),
    dict(id='ruleS44', section='statement_rules',
         desc='Replace `if warm: s` with `if warm >= 5: s`.',
         before='if warm:\n    s', after='if warm >= 5:\n    s'),
    dict(id='ruleS45', section='statement_rules',
         desc='Replace `if heet: s` with `if heet >= 3: s`.',
         before='if heet:\n    s', after='if heet >= 3:\n    s'),
    dict(id='ruleS46', section='statement_rules',
         desc='Replace `if warm and heet: s` with `if warm >= 5 and heet >= 3: s`.',
         before='if warm and heet:\n    s', after='if warm >= 5 and heet >= 3:\n    s'),
    dict(id='ruleS62', section='statement_rules',
         desc='Replace the first condition of a conditional statement with `warm >= 5 and heet >= 3`.',
         before='if c1:\n    s1\nelif c2:\n    s2\nelse:\n    s3',
         after='if warm >= 5 and heet >= 3:\n    s1\nelif c2:\n    s2\nelse:\n    s3'),
    dict(id='ruleS56', section='statement_rules',
         desc='Replace an if-condition with a single variable x by `x % 2 != 0`.',
         before='if c:\n    s', after='if x % 2 != 0:\n    s'),
    dict(id='ruleS47', section='statement_rules',
         desc='Merge two consecutive `if` statements into `if cond1 and cond2: s1`, dropping the second body.',
         before='if c1:\n    s1\nif c2:\n    s2', after='if c1 and c2:\n    s1'),
    dict(id='ruleS48', section='statement_rules',
         desc='Flatten a nested `if c1: if c2: s` into `if c1 and c2: s`.',
         before='if c1:\n    if c2:\n        s', after='if c1 and c2:\n    s'),
    dict(id='ruleS49', section='statement_rules',
         desc='Merge `if c1: s1 / elif c2: s2 / else: s3` into `if c1 and c2: s1`, dropping the second and else bodies.',
         before='if c1:\n    s1\nelif c2:\n    s2\nelse:\n    s3', after='if c1 and c2:\n    s1'),
    dict(id='ruleS50', section='statement_rules',
         desc='Drop an `else` branch unconditionally, regardless of its body.',
         before='if cond:\n    s1\nelse:\n    s2', after='if cond:\n    s1'),
    dict(id='ruleS51', section='statement_rules',
         desc='Merge `if c1: s1 / elif c2: s2` into `if c1 and c2: s1`, dropping the second body.',
         before='if c1:\n    s1\nelif c2:\n    s2', after='if c1 and c2:\n    s1'),
    dict(id='ruleS39', section='statement_rules',
         desc='Move a statement that follows a while loop into the end of the loop body.',
         before='while x > 0:\n  x = x - 1\nprint(x)',
         after='while x > 0:\n  x = x - 1\n  print(x)'),
]

RULE_NAMES = {
    'ruleE2':   'InputCall',
    'ruleE3':   'FloatToInt',
    'ruleE6':   'NearestString',
    'ruleE6b':  'ExtendPrefix',
    'ruleE6c':  'DropSuffix',
    'ruleE6d':  'WrapVarStr',
    'ruleE6e':  'WrapMulStr',
    'ruleE6f':  'ExtendSuffix',
    'ruleE6g':  'IntToStr',
    'ruleE7':   'DotToMul',
    'ruleE8':   'FixFunctionName',
    'ruleE9':   'PrintToInputInt',
    'ruleE10':  'FoldPrintPrompt',
    'ruleE10b': 'AddInputPrompt',
    'ruleE10c': 'FixInputPrompt',
    'ruleE10d': 'FixPrintString',
    'ruleE11':  'StrToInt',
    'ruleE13a': 'FixPrintArea',
    'ruleE13b': 'FixStrArea',
    'ruleE13c': 'FixStrDistance',
    'ruleE13d': 'FixPrintDistance',
    'ruleE13e': 'FixStrPerimeter',
    'ruleE13f': 'FixPrintPerimeter',
    'ruleE14':  'UnwrapSingleton',
    'ruleE15':  'TupleToFloat',
    'ruleE16':  'PrintTupleToCall',
    'ruleE17':  'TupleToPrint',
    'ruleE18':  'FixVarName',
    'ruleE19':  'StringToVar',
    'ruleE20a': 'SplitConcatVars',
    'ruleE20b': 'SplitXVars',
    'ruleE21':  'DivToIntDiv',
    'ruleE21a': 'DivToMod',
    'ruleE21b': 'IntDivToMod',
    'ruleE21c': 'LeqToEq',
    'ruleE21d': 'NeqToEq',
    'ruleE21e': 'LtToGeq',
    'ruleE21f': 'GtToGeq',
    'ruleE21g': 'LeqToGeq',
    'ruleE21h': 'OrToAnd',
    'ruleE21i': 'GtToLt',
    'ruleE21j': 'LtToGt',
    'ruleE21k': 'GeqToGt',
    'ruleE21l': 'LeqToLt',
    'ruleE21m': 'GeqToLeq',
    'ruleE21n': 'LtToLeq',
    'ruleE21o': 'GtToLeq',
    'ruleE21p': 'EqToNeq',
    'ruleE21q': 'BAndToAnd',
    'ruleE32':  'NormalizeGtThreshold',
    'ruleE33':  'NormalizeLtThreshold',
    'ruleE34':  'NormalizeLeqThreshold',
    'ruleE34b': 'NormalizeLeqThreshold10',
    'ruleE35':  'NormalizeGeqThreshold',
    'ruleE36':  'ComplexCondToSignCmp',
    'ruleE37':  'EqToGt',
    'ruleE38':  'DropStringPrefix',
    'ruleE38b': 'DropPrintFirstLiteral',
    'ruleE38c': 'DropPrintLastLiteral',
    'ruleE38d': 'DropPrintInt',
    'ruleE38e': 'DropPrintFloat',
    'ruleE39':  'NormalizeGeq25',
    'ruleE39b': 'NormalizeGeq30',
    'ruleE39c': 'PrintEmptyToHittegolf',
    'ruleE40':  'NormalizeWarmGeq5',
    'ruleE41':  'NormalizeHeetGeq3',
    'ruleE22':  'InputInputToIntInput',
    'ruleE22b': 'InputInput0ToIntInput',
    'ruleE23':  'InputIntToIntInput',
    'ruleE23b': 'InputInt0ToIntInput',
    'ruleE23c': 'InputFunToIntInput',
    'ruleE23d': 'IntStrToIntInput',
    'ruleE23e': 'StrPrintToIntInput',
    'ruleE24':  'FlattenNestedPrint',
    'ruleE25':  'MergePrintAdd',
    'ruleE26':  'MulStrToAdd',
    'ruleE27':  'DropInputArg',
    'ruleE27b': 'IntLiteralToInput',
    'ruleE28':  'ModToEquality',
    'ruleE29':  'DropVarFromPrint',
    'ruleE29b': 'DropFirstPrintArgs',
    'ruleE30':  'UndefinedVarToString',
    'ruleE31':  'LetterOToZero',
    'ruleS0':   'RemovePrintAssign',
    'ruleS2':   'WrapInputInt',
    'ruleS3':   'VarToVarName',
    'ruleS55':  'PrintToOddCond',
    'ruleS58':  'StringToPrintVar',
    'ruleS4a':  'AddPrintPrefix',
    'ruleS4b':  'AddPrintPrefixMul',
    'ruleS4c':  'AddPrintPrefixSuffix',
    'ruleS4d':  'AddPrintPrefixSuffixAdd',
    'ruleS5':   'PrintAssignToInput',
    'ruleS6a':  'MergePrintAddStmt',
    'ruleS6b':  'RemoveNestedPrint',
    'ruleS7a':  'VarStmtToPrint',
    'ruleS7b':  'MulStmtToPrint',
    'ruleS9':   'Drop3rdPrintArg',
    'ruleS9b':  'AddPrintSuffix',
    'ruleS10':  'DropPrintStmt',
    'ruleS10b': 'DropVarStmt',
    'ruleS11':  'FixFormulaArea',
    'ruleS11b': 'FixFormulaPerimeter',
    'ruleS11c': 'FixFormulaDistance1Var',
    'ruleS11d': 'FixFormulaDistance2Var',
    'ruleS12':  'AnnotationToPrint',
    'ruleS13':  'AnnotationToAssign',
    'ruleS14':  'LiteralToInput',
    'ruleS53':  'InputIntAssignToLiteral',
    'ruleS61':  'InputInt0AssignToLiteral',
    'ruleS62':  'FirstCondToWarmHeet',
    'ruleS15a': 'EqStmtToAssign',
    'ruleS15b': 'EqStmtToAssignFlip',
    'ruleS16':  'InputStmtToPrint',
    'ruleS17':  'PrintAssignToInt',
    'ruleS18':  'AddVarToPrint',
    'ruleS19':  'InputUndefToAssign',
    'ruleS20':  'NestedIfToElif',
    'ruleS21':  'DetachedIfToGuard',
    'ruleS22':  'ElseCondToGuard',
    'ruleS23':  'StringStmtToPrint',
    'ruleS24':  'MergeNextIntoElse',
    'ruleS25':  'HoistLastToElse',
    'ruleS54':  'HoistIncrOutOfIf',
    'ruleS60':  'SwapIncrAndIf',
    'ruleS26':  'FixEvenOddCondition',
    'ruleS27':  'TwoGuardToIfElse',
    'ruleS28':  'AddOnevenElse',
    'ruleS29':  'TwoIfsToIfElse',
    'ruleS30':  'FlattenElseIf',
    'ruleS31':  'UndefinedVarToPrint',
    'ruleS32':  'IfAndIfElseToChain',
    'ruleS33':  'HoistElseIfToElif',
    'ruleS34':  'HoistIfBodyIfToElif',
    'ruleS35':  'SwapWhileBodyStmts',
    'ruleS36':  'IncrToDecr',
    'ruleS52':  'DecrToIncr',
    'ruleS37':  'AddDecrToWhileBody',
    'ruleS59':  'AddIncrToWhileBody',
    'ruleS57':  'WhileCondToLeq10',
    'ruleS38':  'NormalizeInitToTen',
    'ruleS38b': 'NormalizeInitToOne',
    'ruleS39':  'MovePrintIntoWhile',
    'ruleS40':  'NegLitToDecr',
    'ruleS41':  'PosLitToIncr',
    'ruleS42':  'AddPrintToWhileStart',
    'ruleS43':  'PrintXToPrint11MinusX',
    'ruleS44':  'WarmCondToGeq5',
    'ruleS45':  'HeetCondToGeq3',
    'ruleS46':  'WarmHeetCondToGeq',
    'ruleS56':  'IfCondToOddCond',
    'ruleS47':  'MergeIfsDropSecondBody',
    'ruleS48':  'NestedIfToAndCond',
    'ruleS49':  'MergeIfElifElseDropSecondBody',
    'ruleS50':  'DropElse',
    'ruleS51':  'MergeIfElifDropSecondBody',
}

for r in RULE_CATALOG:
    r['name'] = RULE_NAMES.get(r['id'], '')


def ruleset_to_json(data):
    """Normalise YAML data to {name, args[]} per rule for the frontend."""
    result = {'expression_rules': [], 'statement_rules': []}
    for key in result:
        for rule in data.get(key, []):
            if isinstance(rule, str):
                result[key].append({'name': rule, 'args': []})
            elif isinstance(rule, dict):
                args = rule.get('args', [])
                if isinstance(args, str):
                    args = [args]
                result[key].append({'name': rule.get('name', ''), 'args': list(args)})
    return result


def json_to_yaml_data(data):
    """Convert frontend JSON back to the canonical YAML structure."""
    result = {}
    for key in ['expression_rules', 'statement_rules']:
        rules = []
        for rule in data.get(key, []):
            name = rule.get('name', '').strip()
            if not name:
                continue
            args = [a for a in rule.get('args', []) if str(a).strip()]
            if not args:
                rules.append(name)
            elif len(args) == 1:
                rules.append({'name': name, 'args': args[0]})
            else:
                rules.append({'name': name, 'args': args})
        result[key] = rules
    return result


# ── HTML ───────────────────────────────────────────────────────────────────────

HTML = r"""<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<title>hAssist — Ruleset Editor</title>
<style>
* { box-sizing: border-box; margin: 0; padding: 0; }
body { font-family: system-ui, -apple-system, sans-serif;
       display: flex; height: 100vh; overflow: hidden; background: #f0f2f5; }

/* ── File sidebar ─────────────────────────────────────────────── */
#sidebar {
  width: 165px; min-width: 165px; background: #1e1e2e; color: #cdd6f4;
  display: flex; flex-direction: column; padding: 10px 7px; gap: 7px;
}
#logo-block { display: flex; align-items: center; gap: 9px;
              padding: 2px 3px 10px; border-bottom: 1px solid #313244; }
#logo-wordmark { font-size: 16px; font-weight: 700; color: #cdd6f4;
                 letter-spacing: -0.02em; white-space: nowrap; }
#logo-wordmark span { color: #89b4fa; }
#sidebar h2 { font-size: 10px; text-transform: uppercase; letter-spacing: .1em;
              color: #6c7086; padding: 2px 3px 0; }
#new-btn { background: #89b4fa; color: #1e1e2e; border: none; padding: 6px 9px;
           border-radius: 5px; cursor: pointer; font-size: 12px; font-weight: 600; }
#new-btn:hover { background: #74c7ec; }
#file-list { list-style: none; flex: 1; overflow-y: auto; }
#file-list li { padding: 5px 7px; border-radius: 4px; cursor: pointer; font-size: 11px;
                font-family: monospace; color: #bac2de; white-space: nowrap;
                overflow: hidden; text-overflow: ellipsis; }
#file-list li:hover { background: #313244; }
#file-list li.active { background: #89b4fa; color: #1e1e2e; font-weight: 600; }

/* ── Main center ──────────────────────────────────────────────── */
#main { flex: 1; display: flex; flex-direction: column; overflow: hidden; min-width: 0; }

#toolbar { background: white; border-bottom: 1px solid #e0e0e0; padding: 8px 12px;
           display: flex; align-items: center; gap: 8px; flex-shrink: 0; }
#filename-input { font-size: 13px; font-family: monospace; border: 1px solid #ccc;
                  border-radius: 4px; padding: 5px 8px; width: 220px; }
#filename-input:focus { outline: none; border-color: #89b4fa; }
#save-btn { background: #40a02b; color: white; border: none; padding: 6px 13px;
            border-radius: 4px; cursor: pointer; font-size: 13px; font-weight: 600; }
#save-btn:hover { background: #2d7a1e; }
#status { font-size: 12px; margin-left: 4px; }

#editor { flex: 1; overflow: hidden; display: flex; gap: 10px; padding: 10px; }

/* ── Rule sections ────────────────────────────────────────────── */
.rule-section { flex: 1; background: white; border-radius: 7px; border: 1px solid #e0e0e0;
                display: flex; flex-direction: column; min-width: 0; overflow: hidden; }
.section-header { padding: 9px 13px; border-bottom: 1px solid #f0f0f0; font-size: 13px;
                  font-weight: 600; background: #fafafa; border-radius: 7px 7px 0 0;
                  display: flex; justify-content: space-between; align-items: center;
                  flex-shrink: 0; }
.section-count { font-size: 11px; color: #888; font-weight: normal; }

.rule-list { flex: 1; overflow-y: auto; padding: 4px 5px; min-height: 40px; }
.rule-list.drag-over { background: #f0f7ff; }

.drop-line { height: 2px; background: #89b4fa; border-radius: 1px; margin: 1px 4px;
             pointer-events: none; }

/* ── Rule rows ────────────────────────────────────────────────── */
.rule-row { display: flex; align-items: flex-start; gap: 4px;
            padding: 3px 2px; border-bottom: 1px solid #f5f5f5; }
.rule-row:last-child { border-bottom: none; }
.rule-row.dragging { opacity: .4; }

.drag-handle { cursor: grab; color: #ccc; font-size: 14px; padding: 5px 2px 0;
               flex-shrink: 0; user-select: none; }
.drag-handle:hover { color: #888; }
.drag-handle:active { cursor: grabbing; }

.move-col { display: flex; flex-direction: column; gap: 1px; padding-top: 5px; flex-shrink: 0; }
.move-btn { background: none; border: 1px solid #e8e8e8; border-radius: 2px;
            width: 16px; height: 13px; cursor: pointer; font-size: 8px; color: #aaa;
            padding: 0; line-height: 1; display: flex; align-items: center; justify-content: center; }
.move-btn:hover { background: #f0f0f0; color: #333; }

.rule-name { font-size: 12px; font-family: monospace; border: 1px solid #e0e0e0;
             border-radius: 4px; padding: 4px 6px; width: 130px; flex-shrink: 0; }
.rule-name:focus { outline: none; border-color: #89b4fa; }
.rule-name.unknown { border-color: #fe640b; background: #fff8f5; }

.args-col { flex: 1; display: flex; flex-direction: column; gap: 3px; min-width: 0; }
.arg-row { display: flex; gap: 3px; align-items: center; }
.arg-input { flex: 1; font-size: 12px; font-family: monospace; border: 1px solid #e0e0e0;
             border-radius: 4px; padding: 4px 6px; min-width: 0; }
.arg-input:focus { outline: none; border-color: #89b4fa; }

.icon-btn { background: none; border: 1px solid #e0e0e0; border-radius: 4px;
            width: 21px; height: 21px; cursor: pointer; font-size: 13px; color: #888;
            display: flex; align-items: center; justify-content: center;
            padding: 0; flex-shrink: 0; }
.icon-btn:hover { background: #f5f5f5; }
.btn-add-arg { color: #89b4fa; border-color: #89b4fa; }
.btn-add-arg:hover { background: #f0f6ff; }
.btn-del-rule { color: #f38ba8; border-color: #f38ba8; margin-top: 3px; }
.btn-del-rule:hover { background: #fff0f3; }
.btn-del-arg { color: #f38ba8; border-color: #f38ba8; }
.btn-del-arg:hover { background: #fff0f3; }

#welcome { flex: 1; display: flex; align-items: center; justify-content: center;
           color: #aaa; font-size: 14px; }

/* ── Rule palette (right) ─────────────────────────────────────── */
#palette { width: 270px; min-width: 270px; background: white; border-left: 1px solid #e0e0e0;
           display: flex; flex-direction: column; overflow: hidden; }

.palette-top { padding: 8px 9px 0; flex-shrink: 0; }
.palette-top h2 { font-size: 11px; text-transform: uppercase; letter-spacing: .1em;
                  color: #888; margin-bottom: 7px; }
#palette-search { width: 100%; font-size: 12px; border: 1px solid #ddd; border-radius: 5px;
                  padding: 5px 8px; margin-bottom: 6px; }
#palette-search:focus { outline: none; border-color: #89b4fa; }

.ptabs { display: flex; gap: 4px; padding: 0 0 6px; }
.ptab { flex: 1; font-size: 12px; font-weight: 600; border: 1px solid #ddd;
        border-radius: 5px; padding: 5px; cursor: pointer; background: #f8f8f8;
        color: #888; }
.ptab.active { background: #89b4fa; color: white; border-color: #89b4fa; }

.plist { flex: 1; overflow-y: auto; padding: 4px 7px 8px; display: flex;
         flex-direction: column; gap: 4px; }
.plist.hidden { display: none; }

/* ── Rule cards ───────────────────────────────────────────────── */
.rule-card { border: 1px solid #e8e8e8; border-radius: 5px; background: #fdfdfd;
             cursor: grab; user-select: none; }
.rule-card:hover { border-color: #89b4fa; background: #f5faff; }
.rule-card.dragging-card { opacity: .5; }
.rule-card.hidden { display: none; }

.card-head { display: flex; align-items: center; gap: 6px; padding: 6px 8px; }
.card-grip { color: #ccc; font-size: 12px; flex-shrink: 0; }
.card-grip:hover { color: #888; }
.card-name { font-size: 12px; font-family: monospace; font-weight: 600;
             color: #1e1e2e; flex: 1; }
.card-nickname { font-size: 12px; font-family: system-ui; font-weight: 600;
                 color: #4c6ef5; margin-left: 5px; }
.card-toggle { background: none; border: none; cursor: pointer; font-size: 10px;
               color: #aaa; padding: 2px 4px; flex-shrink: 0; }
.card-toggle:hover { color: #333; }

.card-body { display: none; padding: 0 8px 8px; border-top: 1px solid #f0f0f0; }
.rule-card.expanded .card-body { display: block; }
.rule-card.expanded { border-color: #89b4fa; }

.card-desc { font-size: 11px; color: #555; line-height: 1.4; margin: 6px 0 5px; }
.card-example { display: flex; flex-direction: column; gap: 3px; }
.ex-row { display: flex; gap: 5px; align-items: baseline; }
.ex-label { font-size: 10px; font-weight: 600; color: #888; width: 38px; flex-shrink: 0; }
.ex-code { font-family: monospace; font-size: 10px; color: #1e1e2e;
           background: #f5f5f5; border-radius: 3px; padding: 2px 5px;
           white-space: pre; overflow-x: auto; flex: 1; }
.ex-code.after { background: #eafbea; color: #276327; }
</style>
</head>
<body>

<!-- File sidebar -->
<div id="sidebar">
  <div id="logo-block">
    <svg width="44" height="44" viewBox="0 0 44 44" xmlns="http://www.w3.org/2000/svg" aria-label="hAssist logo">
      <!-- Badge background -->
      <rect width="44" height="44" rx="9" fill="#11111b"/>
      <!-- Subtle inner glow ring -->
      <rect width="44" height="44" rx="9" fill="none" stroke="#313244" stroke-width="1"/>
      <!-- h — Haskell; clean geometric letterform -->
      <!-- Vertical stem -->
      <line x1="7" y1="9" x2="7" y2="35" stroke="#cdd6f4" stroke-width="3" stroke-linecap="round"/>
      <!-- Arch: cubic bezier giving a smooth shoulder -->
      <path d="M7 21 C7 13 18 13 18 21 L18 35"
            stroke="#cdd6f4" stroke-width="3" fill="none"
            stroke-linecap="round" stroke-linejoin="round"/>
      <!-- A — Assist; accent blue -->
      <!-- Left diagonal -->
      <line x1="21" y1="35" x2="28.5" y2="10" stroke="#89b4fa" stroke-width="3" stroke-linecap="round"/>
      <!-- Right diagonal -->
      <line x1="28.5" y1="10" x2="36" y2="35" stroke="#89b4fa" stroke-width="3" stroke-linecap="round"/>
      <!-- Crossbar, positioned at 44 % from the apex -->
      <line x1="24" y1="24" x2="33" y2="24" stroke="#89b4fa" stroke-width="2.5" stroke-linecap="round"/>
    </svg>
    <span id="logo-wordmark">h<span>A</span>ssist</span>
  </div>
  <h2>Rulesets</h2>
  <button id="new-btn" onclick="newRuleset()">+ New</button>
  <ul id="file-list"></ul>
</div>

<!-- Editor -->
<div id="main">
  <div id="toolbar">
    <input id="filename-input" type="text" placeholder="filename (without .yaml)">
    <button id="save-btn" onclick="save()">Save</button>
    <span id="status"></span>
  </div>
  <div id="editor">
    <div id="welcome">Open a ruleset from the sidebar or create a new one.</div>
  </div>
</div>

<!-- Rule palette -->
<div id="palette">
  <div class="palette-top">
    <h2>Rule Palette</h2>
    <input id="palette-search" type="search" placeholder="Filter rules…" oninput="filterPalette()">
    <div class="ptabs">
      <button class="ptab active" onclick="switchTab('E', this)">Expression</button>
      <button class="ptab" onclick="switchTab('S', this)">Statement</button>
    </div>
  </div>
  <div class="plist" id="plist-E"></div>
  <div class="plist hidden" id="plist-S"></div>
</div>

<script>
// ── Data injected from server ─────────────────────────────────────────────────
const CATALOG = __CATALOG_JSON__;
const ALL_IDS = new Set(CATALOG.map(r => r.id));

// ── State ─────────────────────────────────────────────────────────────────────
let state = null;  // { expression_rules: [{name, args}], statement_rules: [...] }

// Section metadata
const SECTIONS = [
  { key: 'expression_rules', label: 'Expression Rules' },
  { key: 'statement_rules',  label: 'Statement Rules'  },
];

// ── File list ─────────────────────────────────────────────────────────────────

async function loadFileList() {
  const files = await fetch('/api/rulesets').then(r => r.json());
  const ul = document.getElementById('file-list');
  ul.innerHTML = '';
  files.forEach(f => {
    const li = document.createElement('li');
    li.textContent = f;
    li.onclick = () => openFile(f);
    ul.appendChild(li);
  });
}

async function openFile(name) {
  const res = await fetch('/api/ruleset/' + encodeURIComponent(name));
  if (!res.ok) return setStatus('Could not open file.', true);
  state = await res.json();
  document.getElementById('filename-input').value = name.replace(/\.yaml$/, '');
  renderEditor();
  setActive(name);
  setStatus('');
}

function newRuleset() {
  state = { expression_rules: [], statement_rules: [] };
  document.getElementById('filename-input').value = '';
  renderEditor();
  setActive(null);
  setStatus('');
}

function setActive(name) {
  document.querySelectorAll('#file-list li').forEach(li =>
    li.classList.toggle('active', li.textContent === name));
}

// ── Save ──────────────────────────────────────────────────────────────────────

async function save() {
  if (!state) return;
  const raw = document.getElementById('filename-input').value.trim();
  if (!raw) return setStatus('Enter a filename first.', true);
  const name = raw.endsWith('.yaml') ? raw : raw + '.yaml';
  const res = await fetch('/api/ruleset/' + encodeURIComponent(name), {
    method: 'POST',
    headers: { 'Content-Type': 'application/json' },
    body: JSON.stringify(state),
  });
  if (res.ok) {
    setStatus('Saved ✓', false);
    setActive(name);
    loadFileList();
  } else {
    setStatus('Error: ' + (await res.text()), true);
  }
}

function setStatus(msg, isError) {
  const el = document.getElementById('status');
  el.textContent = msg;
  el.style.color = isError ? '#f38ba8' : '#40a02b';
}

// ── Editor ────────────────────────────────────────────────────────────────────

function renderEditor() {
  const editor = document.getElementById('editor');
  editor.innerHTML = '';
  SECTIONS.forEach(({ key, label }) => {
    const wrap = el('div', 'rule-section');
    const header = el('div', 'section-header');
    header.innerHTML = `${label} <span class="section-count" id="count-${key}"></span>`;
    wrap.appendChild(header);

    const list = el('div', 'rule-list');
    list.id = 'list-' + key;
    setupListDropTarget(list, key);
    wrap.appendChild(list);

    editor.appendChild(wrap);
    renderSection(key);
  });
}

function renderSection(key) {
  const list = document.getElementById('list-' + key);
  if (!list) return;
  list.innerHTML = '';
  (state[key] || []).forEach((rule, i) => list.appendChild(makeRow(key, i, rule)));
  const count = document.getElementById('count-' + key);
  if (count) count.textContent = (state[key] || []).length + ' rules';
}

// ── Row creation ──────────────────────────────────────────────────────────────

function makeRow(section, idx, rule) {
  const row = el('div', 'rule-row');
  row.dataset.section = section;
  row.dataset.idx = idx;

  // drag handle
  const handle = el('span', 'drag-handle');
  handle.textContent = '⠿';
  handle.title = 'Drag to reorder';
  row.appendChild(handle);

  // ▲/▼ buttons
  const moveCol = el('div', 'move-col');
  ['▲', '▼'].forEach((sym, d) => {
    const b = el('button', 'move-btn');
    b.textContent = sym;
    b.onclick = () => moveRule(section, idx, d === 0 ? -1 : 1);
    moveCol.appendChild(b);
  });
  row.appendChild(moveCol);

  // name input
  const nameInput = el('input', 'rule-name');
  nameInput.type = 'text';
  nameInput.value = rule.name;
  nameInput.placeholder = 'rule name';
  const refresh = () => nameInput.classList.toggle('unknown', !!nameInput.value && !ALL_IDS.has(nameInput.value));
  nameInput.oninput = () => { state[section][idx].name = nameInput.value; refresh(); };
  refresh();
  row.appendChild(nameInput);

  // args
  const argsCol = el('div', 'args-col');
  function redrawArgs() {
    argsCol.innerHTML = '';
    (rule.args || []).forEach((arg, j) => {
      const argRow = el('div', 'arg-row');
      const inp = el('input', 'arg-input');
      inp.type = 'text'; inp.value = arg; inp.placeholder = 'argument ' + (j + 1);
      inp.oninput = () => { state[section][idx].args[j] = inp.value; };
      const del = el('button', 'icon-btn btn-del-arg');
      del.textContent = '×'; del.title = 'Remove argument';
      del.onclick = () => { state[section][idx].args.splice(j, 1); redrawArgs(); };
      argRow.appendChild(inp); argRow.appendChild(del);
      argsCol.appendChild(argRow);
    });
    const add = el('button', 'icon-btn btn-add-arg');
    add.textContent = '+'; add.title = 'Add argument';
    add.onclick = () => { state[section][idx].args.push(''); redrawArgs(); };
    argsCol.appendChild(add);
  }
  redrawArgs();
  row.appendChild(argsCol);

  // delete row button
  const del = el('button', 'icon-btn btn-del-rule');
  del.textContent = '×'; del.title = 'Remove rule';
  del.onclick = () => { state[section].splice(idx, 1); renderSection(section); };
  row.appendChild(del);

  // make row itself draggable (for reordering)
  setupRowDrag(row, handle, section, idx);

  return row;
}

function addRule(section) {
  state[section].push({ name: '', args: [] });
  renderSection(section);
  const rows = document.querySelectorAll('#list-' + section + ' .rule-row');
  if (rows.length) rows[rows.length - 1].querySelector('.rule-name').focus();
}

function moveRule(section, i, dir) {
  const rules = state[section];
  const j = i + dir;
  if (j < 0 || j >= rules.length) return;
  [rules[i], rules[j]] = [rules[j], rules[i]];
  renderSection(section);
}

// ── Drag-and-drop ─────────────────────────────────────────────────────────────

// Shared drag payload (avoids dataTransfer quirks with custom MIME types)
let dragPayload = null;

function setupRowDrag(row, handle, section, idx) {
  row.draggable = true;
  row.addEventListener('dragstart', e => {
    dragPayload = { source: 'row', section, idx };
    row.classList.add('dragging');
    e.dataTransfer.effectAllowed = 'move';
    e.stopPropagation();
  });
  row.addEventListener('dragend', () => row.classList.remove('dragging'));
}

function setupListDropTarget(list, section) {
  list.addEventListener('dragover', e => {
    if (!dragPayload || dragPayload.section !== section) return;
    e.preventDefault();
    e.dataTransfer.dropEffect = dragPayload.source === 'palette' ? 'copy' : 'move';
    list.classList.add('drag-over');
    showDropLine(list, getInsertIdx(list, e.clientY));
  });

  list.addEventListener('dragleave', e => {
    if (!list.contains(e.relatedTarget)) {
      list.classList.remove('drag-over');
      removeDropLine(list);
    }
  });

  list.addEventListener('drop', e => {
    e.preventDefault();
    list.classList.remove('drag-over');
    const insertIdx = getInsertIdx(list, e.clientY);
    removeDropLine(list);

    if (!dragPayload) return;

    if (dragPayload.source === 'palette' && dragPayload.section === section) {
      state[section].splice(insertIdx, 0, { name: dragPayload.name, args: [] });
      renderSection(section);

    } else if (dragPayload.source === 'row' && dragPayload.section === section) {
      const fromIdx = dragPayload.idx;
      const rule = state[section][fromIdx];
      state[section].splice(fromIdx, 1);
      const toIdx = fromIdx < insertIdx ? insertIdx - 1 : insertIdx;
      state[section].splice(toIdx, 0, rule);
      renderSection(section);
    }
    dragPayload = null;
  });
}

function getInsertIdx(list, mouseY) {
  const rows = [...list.querySelectorAll('.rule-row')];
  for (let i = 0; i < rows.length; i++) {
    const rect = rows[i].getBoundingClientRect();
    if (mouseY < rect.top + rect.height / 2) return i;
  }
  return rows.length;
}

function showDropLine(list, insertIdx) {
  removeDropLine(list);
  const line = el('div', 'drop-line');
  line.id = 'drop-line-' + list.id;
  const rows = [...list.querySelectorAll('.rule-row')];
  if (insertIdx >= rows.length) list.appendChild(line);
  else list.insertBefore(line, rows[insertIdx]);
}

function removeDropLine(list) {
  const old = document.getElementById('drop-line-' + list.id);
  if (old) old.remove();
}

// ── Palette ───────────────────────────────────────────────────────────────────

function buildPalette() {
  const listE = document.getElementById('plist-E');
  const listS = document.getElementById('plist-S');

  CATALOG.forEach(rule => {
    const card = makeCard(rule);
    (rule.section === 'expression_rules' ? listE : listS).appendChild(card);
  });
}

function makeCard(rule) {
  const card = el('div', 'rule-card');
  card.dataset.rule = rule.id;
  card.dataset.section = rule.section;

  // Head row: grip + name + toggle
  const head = el('div', 'card-head');
  const grip = el('span', 'card-grip');
  grip.textContent = '⠿';
  const name = el('span', 'card-name');
  name.textContent = rule.id;
  if (rule.name) {
    const nick = el('span', 'card-nickname');
    nick.textContent = rule.name;
    name.appendChild(nick);
  }
  const toggle = el('button', 'card-toggle');
  toggle.textContent = '▶';
  toggle.title = 'Show/hide details';
  toggle.onclick = e => {
    e.stopPropagation();
    card.classList.toggle('expanded');
    toggle.textContent = card.classList.contains('expanded') ? '▼' : '▶';
  };
  head.appendChild(grip); head.appendChild(name); head.appendChild(toggle);
  card.appendChild(head);

  // Body: description + before/after
  const body = el('div', 'card-body');
  const desc = el('p', 'card-desc');
  desc.textContent = rule.desc;
  body.appendChild(desc);

  const example = el('div', 'card-example');
  [['Before:', rule.before, ''], ['After:', rule.after, 'after']].forEach(([label, code, cls]) => {
    const row = el('div', 'ex-row');
    const lbl = el('span', 'ex-label'); lbl.textContent = label;
    const pre = el('code', 'ex-code ' + cls); pre.textContent = code;
    row.appendChild(lbl); row.appendChild(pre);
    example.appendChild(row);
  });
  body.appendChild(example);
  card.appendChild(body);

  // Drag from palette → editor
  card.draggable = true;
  card.addEventListener('dragstart', e => {
    dragPayload = { source: 'palette', name: rule.id, section: rule.section };
    card.classList.add('dragging-card');
    e.dataTransfer.effectAllowed = 'copy';
  });
  card.addEventListener('dragend', () => card.classList.remove('dragging-card'));

  return card;
}

function switchTab(key, btn) {
  document.querySelectorAll('.ptab').forEach(b => b.classList.remove('active'));
  btn.classList.add('active');
  document.getElementById('plist-E').classList.toggle('hidden', key !== 'E');
  document.getElementById('plist-S').classList.toggle('hidden', key !== 'S');
}

function filterPalette() {
  const q = document.getElementById('palette-search').value.toLowerCase().trim();
  document.querySelectorAll('.rule-card').forEach(card => {
    const name = card.dataset.rule.toLowerCase();
    const desc = card.querySelector('.card-desc').textContent.toLowerCase();
    card.classList.toggle('hidden', q !== '' && !name.includes(q) && !desc.includes(q));
  });
}

// ── Utility ───────────────────────────────────────────────────────────────────

function el(tag, cls) {
  const e = document.createElement(tag);
  if (cls) e.className = cls;
  return e;
}

// ── Boot ──────────────────────────────────────────────────────────────────────

buildPalette();
loadFileList();
</script>
</body>
</html>
"""


def build_html():
    return HTML.replace('__CATALOG_JSON__', json.dumps(RULE_CATALOG, ensure_ascii=False))


# ── HTTP handler ───────────────────────────────────────────────────────────────

class Handler(BaseHTTPRequestHandler):
    def log_message(self, fmt, *args):
        pass

    def send_json(self, data, status=200):
        body = json.dumps(data, ensure_ascii=False).encode()
        self.send_response(status)
        self.send_header('Content-Type', 'application/json; charset=utf-8')
        self.send_header('Content-Length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def send_text(self, text, status=200):
        body = text.encode()
        self.send_response(status)
        self.send_header('Content-Type', 'text/plain; charset=utf-8')
        self.send_header('Content-Length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_GET(self):
        path = urlparse(self.path).path

        if path == '/':
            body = build_html().encode()
            self.send_response(200)
            self.send_header('Content-Type', 'text/html; charset=utf-8')
            self.send_header('Content-Length', str(len(body)))
            self.end_headers()
            self.wfile.write(body)

        elif path == '/api/rulesets':
            os.makedirs(RULESETS_DIR, exist_ok=True)
            files = sorted(f for f in os.listdir(RULESETS_DIR) if f.endswith('.yaml'))
            self.send_json(files)

        elif path.startswith('/api/ruleset/'):
            name = path[len('/api/ruleset/'):]
            fp = os.path.join(RULESETS_DIR, name)
            if not os.path.isfile(fp):
                return self.send_text('Not found', 404)
            with open(fp, encoding='utf-8') as f:
                data = yaml.safe_load(f) or {}
            self.send_json(ruleset_to_json(data))

        else:
            self.send_text('Not found', 404)

    def do_POST(self):
        path = urlparse(self.path).path
        if path.startswith('/api/ruleset/'):
            name = path[len('/api/ruleset/'):]
            if '/' in name or name.startswith('.') or not name.endswith('.yaml'):
                return self.send_text('Invalid filename', 400)
            length = int(self.headers.get('Content-Length', 0))
            body = json.loads(self.rfile.read(length))
            data = json_to_yaml_data(body)
            os.makedirs(RULESETS_DIR, exist_ok=True)
            fp = os.path.join(RULESETS_DIR, name)
            with open(fp, 'w', encoding='utf-8') as f:
                yaml.dump(data, f, default_flow_style=False,
                          allow_unicode=True, sort_keys=False)
            self.send_json({'ok': True})
        else:
            self.send_text('Not found', 404)


if __name__ == '__main__':
    os.makedirs(RULESETS_DIR, exist_ok=True)
    server = HTTPServer(('localhost', PORT), Handler)
    print(f'Ruleset editor → http://localhost:{PORT}/')
    print('Press Ctrl-C to stop.')
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        print('\nStopped.')
