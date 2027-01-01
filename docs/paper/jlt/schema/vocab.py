"""The hand-typed part of the extraction.  Everything here is a phrase of the
paper's prose that names something without an identifier; each entry is
reported in the report as typed by hand.
"""

STOP = set('''the and that its with for not any are has have where which there their this
from into only one each other than through what them they all but may can own every
such when whose does done his her both how who why under over itself
'''.split())

# Needs column of tab:transcription: phrase (regex) -> condition id of Table 1
# (None: the phrase names a condition that Table 1 does not have).
NEEDS_PHRASES = [
    (r"[Aa] local's name not in scope|a local's fresh name", 'C13'),
    (r"assigns only its own locals", 'C01'),
    (r"[Tt]he literal condition", 'C12'),
    (r"[Tt]he guard condition", 'C15'),
    (r"[Tt]he cast condition", 'C16'),
    (r"[Ee]xact types", 'C11'),
    (r"[Tt]he required-expression condition", 'C05'),
    (r"[Tt]he struct condition", None),
    (r"condition on a concept as an expression", ['C17', 'C18']),
    (r"[Tt]he loop condition", 'C08'),
    (r"[Tt]he conjunction condition", 'C07'),
    (r"[Ee]very type parameter can be deduced", 'C14'),
    (r"[Cc]alls only definitions before it", 'C09'),
]

# Needs phrases that name a row of tab:plugs by its content: (words its Place contains, phrase regex)
PLUG_PHRASES = [
    (['widths of the atoms'], r"[Tt]he widths of the atoms"),
    (['order in which the arguments'], r"the order of the arguments"),
    (['lifetime of a parameter'], r"the end of a parameter's lifetime"),
]
BOUNDARY_WORDS = {
    'member access': ['Member access'],
    'assignment at a class type': ['Assignment at a class type'],
}

# C++ names written in \texttt that are not Lean names (besides those inside \cppinline and listings)
CPP_STOPLIST = '''byte bool int char unsigned size_t void const true false if else for while return
static_cast static_assert constexpr template typename requires concept struct namespace using
same_as convertible_to copy_constructible copyable bit_not fold_left strong_order bit_cast
is_iec559 strong_ordering mutable this auto expected gcd operator enable_if
S X'''.split()   # S, X: the struct of registers (tab:loop) and the leaf of Tree (Appendix D)

# \\texttt names that illustrate the citation convention (a-lean.tex), no citation
LEAN_PLACEHOLDERS = {'M.x'}

# Overrides of the fuzzy matcher: doc-comment fragment (first 40 characters) -> condition id
FRAGMENT_OVERRIDES = {
    'the constraints joined as if by `&&` (2b': 'C07',
    'the guard row, for the tests (`Expr.Guar': 'C15',
    'a concept that stands as an expression h': 'C17',
}
# Overrides: short name of a condition row of tab:transcription -> condition id (None: no row of Table 1)
NICK_OVERRIDES = {
    'fresh local': 'C13',
    'one result type': ['C21', 'C06'],
    'one value': 'C22',
    'definitions before': ['C09', 'C10'],
    'guard': 'C15',
    'shape of a required expression': 'C05',
    'no call of its own template': 'C04',
    'exact types': 'C11',
    'converted value': 'C12',
    'one better function': 'C20',
    'defined once': 'C19',
}
# the same, for a name used twice, by (name, line)
NICK_LINE_OVERRIDES = {
}
