"""Index of the C++ draft's LaTeX source at the N4950 tag: stable names,
paragraphs per section, and list-item paths per paragraph.

A section is opened by \\rSecN[name], \\infannex{name}, \\normannex{name},
or a term \\definition{term}{name} of [intro.defs] (level 9);
paragraphs are counted by \\pnum and restart at each section.  An item path
n.k(.j...) is counted from \\item inside itemize/enumerate environments,
nested, below paragraph n (items in notes and examples are counted too).
"""
import os
import re

SEC = re.compile(r'\\rSec(\d)\[([^\]]+)\]|\\(?:inf|norm)annex\{([^}]+)\}|\\definition\{[^}]*\}\{([^}]+)\}')
TOKEN = re.compile(r'\\rSec\d\[[^\]]+\]|\\(?:inf|norm)annex\{[^}]+\}|\\definition\{[^}]*\}\{[^}]+\}|\\pnum\b|'
                   r'\\begin\{(?:itemize|enumerate)\}|\\end\{(?:itemize|enumerate)\}|\\item\b')


def strip_comments(text):
    return re.sub(r'(?<!\\)%.*', '', text)


def build(source_dir):
    """Return {name: {'file', 'level', 'paras': int, 'items': set of 'n.k...' , 'parent'}}."""
    index = {}
    files = sorted(f for f in os.listdir(source_dir) if f.endswith('.tex'))
    for fn in files:
        text = strip_comments(open(os.path.join(source_dir, fn), encoding='utf-8').read())
        cur = None
        stack = []      # list counters
        para = 0
        top = 0
        parents = {}
        for m in TOKEN.finditer(text):
            tok = m.group(0)
            sm = SEC.match(tok)
            if sm:
                if sm.group(2):
                    level, name = int(sm.group(1)), sm.group(2)
                elif sm.group(4):
                    level, name = 9, sm.group(4)     # a term of [intro.defs]
                else:
                    level, name = 0, sm.group(3)
                parents[level] = name
                parent = parents.get(level - 1) if level > 0 else None
                cur = index.setdefault(name, {'file': fn, 'level': level, 'paras': 0,
                                              'items': set(), 'parent': parent})
                para = 0
                stack = []
            elif cur is None:
                continue
            elif tok == '\\pnum':
                para += 1
                cur['paras'] = para
                stack = []
                top = 0
            elif tok.startswith('\\begin'):
                # the items of a paragraph are numbered on across its top-level lists
                stack.append(top if not stack else 0)
            elif tok.startswith('\\end'):
                if stack:
                    last = stack.pop()
                    if not stack:
                        top = last
            elif tok == '\\item':
                if stack and para:
                    stack[-1] += 1
                    cur['items'].add('.'.join([str(para)] + [str(c) for c in stack]))
    return index


def check(index, name, para):
    """None if `name/para` resolves, else the reason."""
    if name not in index:
        return 'no such stable name'
    if not para:
        return None
    e = index[name]
    head = para.split('.')[0]
    if not head.isdigit():
        return 'malformed paragraph'
    if int(head) < 1 or int(head) > e['paras']:
        return 'paragraph %s beyond %d paragraphs' % (head, e['paras'])
    if '.' in para and para not in e['items']:
        return 'item %s not found (paragraph %s has items %s)' % (
            para, head, ','.join(sorted((i for i in e['items'] if i.split('.')[0] == head),
                                        key=lambda s: [int(x) for x in s.split('.')])) or 'none')
    return None


if __name__ == '__main__':
    import sys
    idx = build(sys.argv[1])
    for q in sys.argv[2:]:
        n, _, p = q.partition('/')
        print(q, check(idx, n, p), idx.get(n, {}).get('paras'))
