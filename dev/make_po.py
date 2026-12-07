"""Writes jamovi/i18n/ja.po and zh_Hans.po from dev/translations.py and reports strings without a translation
and printf placeholders that do not match.

usage: python dev/make_po.py <template.po>      (see dev/msgids.py for how the template is made)
"""
import os, re, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from msgids import collect, ROOT
from translations import T

SPEC = re.compile(r"%(?:\d+\$)?[-+ 0#]*\d*(?:\.\d+)?[dsfg]|%%")


def kinds(s):
    return sorted(re.sub(r"\d+\$", "", m) for m in SPEC.findall(s))


def quote(s):
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n") + '"'


def main(template):
    table = {}
    for en, ja, zh in T:
        assert table.get(en, (ja, zh)) == (ja, zh), "two different translations: " + en
        table[en] = (ja, zh)
    need = collect(template)
    missing = [s for s in need if s not in table]
    unused = [s for s in table if s not in need]
    bad = [en for en, (ja, zh) in table.items() if ("%" in en and ("%d" in en or "%s" in en or "%." in en or "$s" in en))
           and (kinds(ja) != kinds(en) or kinds(zh) != kinds(en))]
    for lang, col in (("ja", 0), ("zh_Hans", 1)):
        out = ['msgid ""', 'msgstr ""', '"MIME-Version: 1.0\\n"', '"Content-Type: text/plain; charset=utf-8\\n"', '"Content-Transfer-Encoding: 8bit\\n"',
               '"POT-Creation-Date: 2026-12-08 00:00:00+0900\\n"', '"Plural-Forms: nplurals=2; plural=(n!=1);\\n"', '"Language: %s\\n"' % lang, ""]
        for s in need:
            if s in table:
                out += ["msgid " + quote(s), "msgstr " + quote(table[s][col]), ""]
        path = os.path.join(ROOT, "jamovi", "i18n", lang + ".po")
        os.makedirs(os.path.dirname(path), exist_ok=True)
        open(path, "w", encoding="utf8", newline="\n").write("\n".join(out))
    print("needed", len(need), "| missing", len(missing), "| unused", len(unused), "| placeholder mismatch", len(bad))
    for s in missing:
        print("  missing:", repr(s))
    for s in bad:
        print("  placeholders:", repr(s))


if __name__ == "__main__":
    main(sys.argv[1])
