"""All strings that need a translation: those jmvtools extracts from the yaml files (template .po given as argument)
plus the literals passed to xl() or ts_stop() in R/.

usage: python dev/msgids.py <template.po>
The template is made on a copy of the module with jmvtools::i18nCreate("ja", home = ...), because that call writes into jamovi/i18n.
"""
import ast, glob, os, re, sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
LITERAL = r'"(?:[^"\\]|\\.)*"'


def unquote(q):
    return ast.literal_eval(q)


def from_po(path):
    out, current = [], None
    for line in open(path, encoding="utf8"):
        line = line.rstrip("\r\n")
        if line.startswith("msgid "):
            current = [unquote(line[6:])]
        elif line.startswith("msgstr") and current is not None:
            s = "".join(current)
            if s:
                out.append(s)
            current = None
        elif current is not None and line.startswith('"'):
            current.append(unquote(line))
    return out


def from_r():
    out = []
    for f in sorted(glob.glob(os.path.join(ROOT, "R", "*.R"))):
        if f.endswith((".h.R", "engine_pss.R")):
            continue
        text = open(f, encoding="utf8").read()
        out += [unquote(m) for m in re.findall(r"\b(?:xl|ts_stop)\((" + LITERAL + r")", text)]
    return out


def collect(template):
    seen = {}
    for s in from_po(template) + from_r():
        seen.setdefault(s, None)
    return list(seen)


if __name__ == "__main__":
    for s in collect(sys.argv[1]):
        print(repr(s))
