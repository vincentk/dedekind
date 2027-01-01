"""Text of a paragraph of N4950's sources: stdtext.para(source_dir, name, n) -> plain text."""
import os
import re

_cache = {}


def _plain(s):
    s = re.sub(r'(?<!\\)%.*', '', s)
    for _ in range(3):
        s = re.sub(r'\\(?:tcode|grammarterm|term|defn|defnx|placeholder|keyword|exposid|textit|emph|indextext|deflinkx|deflink|ref|iref|libheader|tref|termref|defnadj|defnadjx)\{([^{}]*)\}(?:\{[^{}]*\})*', r'\1', s)
    s = re.sub(r'\\(?:indexdefn|indextext|index|idxcode|indexlibrary|indexlibraryglobal|indexgrammar|indexhdr|caret|libglobal)\{(?:[^{}]|\{[^{}]*\})*\}', '', s)
    s = re.sub(r'\\[a-zA-Z]+\*?', ' ', s)
    s = s.replace('{', '').replace('}', '').replace('~', ' ').replace('\\', '')
    return re.sub(r'\s+', ' ', s).strip()


def paragraphs(src, name):
    """{n: plain text} of the paragraphs of the section `name`, or None."""
    if not _cache:
        for fn in sorted(os.listdir(src)):
            if fn.endswith('.tex'):
                text = open(os.path.join(src, fn), encoding='utf-8').read()
                for m in re.finditer(r'\\rSec\d\[([^\]]+)\]', text):
                    _cache.setdefault(name_ := m.group(1), (fn, m.end()))
                _cache.setdefault('__files__', {})[fn] = text
    if name not in _cache:
        return None
    fn, pos = _cache[name]
    text = _cache['__files__'][fn]
    nxt = re.search(r'\\rSec\d\[', text[pos:])
    body = text[pos:pos + nxt.start()] if nxt else text[pos:]
    parts = re.split(r'\\pnum\b', body)
    return {i: _plain(p) for i, p in enumerate(parts) if i > 0}


def para(src, name, n):
    ps = paragraphs(src, name)
    if not ps:
        return None
    return ps.get(int(n))
