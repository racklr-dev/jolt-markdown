"""Python port of jolt-markdown (jolt.markdown.core).

A minimal, renderer-agnostic markdown parser: block structure (headings,
quotes, bullets, numbered items, fenced code, tables, tasks, hr) plus inline
spans (**strong**, *em*, _em_, ~~strike~~, `code`, [label](url)), and
span-aware wrapping. No I/O, no external dependency.

Faithful to the Clojure source: a span is {"text": "..", "style": set(...)}
with style a subset of {strong, em, strike, code, link}; a link span also
carries "href". A block is a dict with a "type" key:
    {"type": "heading",  "level": n, "spans": [...]}
    {"type": "quote",    "spans": [...]}
    {"type": "bullet",   "spans": [...]}
    {"type": "numbered", "n": k, "spans": [...]}
    {"type": "task",     "checked?": bool, "spans": [...]}
    {"type": "text",     "spans": [...]}
    {"type": "hr"}
    {"type": "code",     "lines": [...], "lang": ".."}
    {"type": "table",    "rows": [[..]], "aligns": [..]}
"""

import re


def spans_text(spans):
    """The plain text of a span sequence."""
    return "".join(s["text"] for s in spans)


# -- inline -----------------------------------------------------------------

def _word_char(c):
    return bool(re.match(r"\w", c))


# Ordered [regex, style] pairs tried at each position; strong before em so **
# wins over the * rules, and the em rules run last.
_INLINE_RULES = [
    (r"^\*\*(.+?)\*\*", "strong"),
    (r"^~~(.+?)~~", "strike"),
    (r"^`([^`]+?)`", "code"),
    (r"^\[([^\]]+?)\]\(([^)]*)\)", "link"),
    (r"^\*(?!\s)([^*]+?)(?<!\s)\*", "em"),
    (r"^_(?!\s)([^_]+?)(?<!\s)_(?![\w])", "em"),
]


def _try_inline(s, pos):
    """Try each inline rule at pos; return {end, text, style, href?} or None."""
    before_ok = (pos == 0) or not _word_char(s[pos - 1])
    tail = s[pos:]
    for pattern, style in _INLINE_RULES:
        # em needs a word boundary before the marker so snake_case and a*b*c
        # stay literal; the other rules are unambiguous.
        if style == "em" and not before_ok:
            continue
        m = re.match(pattern, tail)
        if m:
            return {
                "end": pos + m.end(),
                "text": m.group(1),
                "style": style,
                "href": m.group(2) if style == "link" else None,
            }
    return None


def parse_inline(text):
    """Parse inline markdown into spans. Plain runs carry style None; each
    styled span carries a set style and, for links, an href."""
    s = str(text)
    n = len(s)
    pos = 0
    out = []
    plain = ""
    while pos < n:
        r = _try_inline(s, pos)
        if r is None:
            plain += s[pos]
            pos += 1
        else:
            if plain:
                out.append({"text": plain, "style": None})
                plain = ""
            span = {"text": r["text"], "style": {r["style"]}}
            if r["style"] == "link":
                span["href"] = r["href"]
            out.append(span)
            pos = r["end"]
    if plain:
        out.append({"text": plain, "style": None})
    return out


# -- blocks -----------------------------------------------------------------

def _hr_line(t):
    s = t.replace(" ", "")
    if not s:
        return False
    c = s[0]
    return c in "-*_" and len(s) >= 3 and all(ch == c for ch in s)


def _table_row(line):
    t = line.strip()
    return t.startswith("|") and "|" in t[1:]


def _table_delimiter(line):
    t = line.strip()
    return t.startswith("|") and "-" in t and all(
        c.isspace() or c in "|:-" for c in t
    )


def _split_table_row(line):
    t = line.strip()
    cells = t.split("|")
    if t.startswith("|"):
        cells = cells[1:]
    if cells and cells[-1].strip() == "":
        cells = cells[:-1]
    return [c.strip() for c in cells]


def _parse_table_aligns(delim_line):
    def align(c):
        if c.startswith(":") and c.endswith(":"):
            return "center"
        if c.endswith(":"):
            return "right"
        return "left"

    return [align(c) for c in _split_table_row(delim_line)]


def _task_line(t):
    if len(t) < 6 or t[0] not in "-*+":
        return None
    rest = t[1:].lstrip()
    if not rest.startswith("["):
        return None
    close = rest.find("]")
    if close < 0:
        return None
    mark = rest[1:close]
    body = None
    if close + 1 < len(rest):
        body = rest[close + 1:].lstrip()
    if mark in ("x", "X", " ") and body is not None:
        return {"checked?": mark in ("x", "X"), "body": body}
    return None


def parse_blocks(text):
    """Parse markdown into blocks. Fenced code is one block with verbatim
    lines and the fence's lang; a table is one block of rows plus the
    delimiter's aligns; inline syntax inside prose is parsed to spans."""
    lines = str(text).split("\n")
    out = []
    i = 0
    n = len(lines)
    in_code = False
    lang = None
    code_buf = []
    tbl_rows = []
    tbl_aligns = []

    while i < n:
        line = lines[i]
        t = line.strip()
        task = _task_line(t)

        if in_code:
            if t.startswith("```"):
                if code_buf:
                    out.append({"type": "code", "lines": list(code_buf), "lang": lang})
                i += 1
                in_code = False
                lang = None
                code_buf = []
            else:
                code_buf.append(line)
                i += 1

        elif t.startswith("```"):
            in_code = True
            lang = t[3:].strip() or None
            code_buf = []
            i += 1

        elif tbl_rows:
            if _table_row(line):
                tbl_rows.append(_split_table_row(line))
                i += 1
            else:
                out.append({"type": "table", "rows": list(tbl_rows), "aligns": list(tbl_aligns)})
                tbl_rows = []
                tbl_aligns = []
                # reprocess the current line

        elif _table_row(line) and i + 1 < n and _table_delimiter(lines[i + 1]):
            tbl_rows = [_split_table_row(line)]
            tbl_aligns = _parse_table_aligns(lines[i + 1])
            i += 2

        elif t.startswith("#"):
            hashes = re.match(r"^#+", t).group(0)
            out.append({"type": "heading", "level": len(hashes),
                        "spans": parse_inline(t[len(hashes):].strip())})
            i += 1

        elif t.startswith(">"):
            out.append({"type": "quote", "spans": parse_inline(t[1:].strip())})
            i += 1

        elif _hr_line(t):
            out.append({"type": "hr"})
            i += 1

        elif task is not None:
            out.append({"type": "task", "checked?": task["checked?"],
                        "spans": parse_inline(task["body"])})
            i += 1

        elif t.startswith("- ") or t.startswith("* ") or t.startswith("+ "):
            out.append({"type": "bullet", "spans": parse_inline(t[2:].strip())})
            i += 1

        elif re.match(r"^\d+\.\s", t):
            nstr = re.match(r"^\d+", t).group(0)
            idx = t.index(".")
            out.append({"type": "numbered", "n": int(nstr),
                        "spans": parse_inline(t[idx + 1:].strip())})
            i += 1

        else:
            out.append({"type": "text", "spans": parse_inline(line)})
            i += 1

    if tbl_rows:
        out.append({"type": "table", "rows": list(tbl_rows), "aligns": list(tbl_aligns)})
    if in_code and code_buf:
        out.append({"type": "code", "lines": list(code_buf), "lang": lang})

    return out


# -- wrapping ---------------------------------------------------------------

def _wrap_seg(seg, base, w):
    """Ranges [start, end] into one line segment at offset base, mirroring a
    greedy word-wrap: leading spaces dropped, one space dropped at each soft
    break, over-long words hard-broken."""
    if len(seg) <= w:
        return [[base, base + len(seg)]]
    t = seg.lstrip()
    lead = len(seg) - len(t)
    rem = t
    off = base + lead
    acc = []
    while True:
        n = len(rem)
        if n <= w:
            acc.append([off, off + n])
            return acc
        chunk = rem[:w]
        cut = chunk.rfind(" ")
        if cut > 0:
            acc.append([off, off + cut])
            rem = rem[cut + 1:]
            off += cut + 1
        else:
            acc.append([off, off + w])
            rem = rem[w:]
            off += w


def _wrap_ranges(s, w):
    """Line ranges [start, end] of s wrapped to width w."""
    ranges = []
    base = 0
    for seg in s.split("\n"):
        n = len(seg)
        ranges.extend(_wrap_seg(seg, base, w))
        base += n + 1
    return ranges


def _slice_spans(spans, offs, start, end):
    """The span fragments covering [start, end) of the flat span text."""
    out = []
    for i in range(len(spans)):
        soff = offs[i]
        slen = len(spans[i]["text"])
        a = max(start, soff)
        b = min(end, soff + slen)
        if a < b:
            span = dict(spans[i])
            span["text"] = spans[i]["text"][a - soff:b - soff]
            out.append(span)
    return out


def wrap_spans(spans, width):
    """Wrap spans into lines no wider than width cells, reflowing at spaces
    like a word-wrap and hard-breaking words longer than the width. A split
    span keeps its style on both fragments; leading spaces and the space at
    each soft break are dropped. Returns a list of lines, each a list of spans."""
    spans = [s for s in spans if s["text"]]
    if not spans:
        return []
    s = "".join(sp["text"] for sp in spans)
    offs = []
    total = 0
    for sp in spans:
        offs.append(total)
        total += len(sp["text"])
    w = max(1, width)
    return [_slice_spans(spans, offs, a, b) for (a, b) in _wrap_ranges(s, w)]
