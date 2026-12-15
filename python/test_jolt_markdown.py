"""Ported test suite for the Python port of jolt-markdown.

Runs under pytest, or directly:  python3 test_jolt_markdown.py
"""

from jolt_markdown import parse_inline, parse_blocks, wrap_spans


def test_inline_plain():
    assert parse_inline("plain text") == [{"text": "plain text", "style": None}]


def test_inline_strong():
    assert parse_inline("**bold**") == [{"text": "bold", "style": {"strong"}}]


def test_inline_em():
    assert parse_inline("*em*") == [{"text": "em", "style": {"em"}}]
    assert parse_inline("_em_") == [{"text": "em", "style": {"em"}}]


def test_inline_strike():
    assert parse_inline("~~gone~~") == [{"text": "gone", "style": {"strike"}}]


def test_inline_code():
    assert parse_inline("`code`") == [{"text": "code", "style": {"code"}}]


def test_inline_link():
    assert parse_inline("[docs](https://x)") == [
        {"text": "docs", "style": {"link"}, "href": "https://x"}
    ]


def test_inline_mixed():
    assert parse_inline("a **b** c") == [
        {"text": "a ", "style": None},
        {"text": "b", "style": {"strong"}},
        {"text": " c", "style": None},
    ]


def test_inline_multi():
    assert parse_inline("run `bb` then [docs](https://x)") == [
        {"text": "run ", "style": None},
        {"text": "bb", "style": {"code"}},
        {"text": " then ", "style": None},
        {"text": "docs", "style": {"link"}, "href": "https://x"},
    ]


def test_inline_guards():
    assert parse_inline("snake_case_here") == [{"text": "snake_case_here", "style": None}]
    assert parse_inline("a * b * c") == [{"text": "a * b * c", "style": None}]


def test_blocks_heading():
    assert parse_blocks("# Title") == [
        {"type": "heading", "level": 1, "spans": [{"text": "Title", "style": None}]}
    ]


def test_blocks_code():
    assert parse_blocks("```clojure\n(defn x [] 1)\n```") == [
        {"type": "code", "lines": ["(defn x [] 1)"], "lang": "clojure"}
    ]


def test_blocks_kinds():
    blocks = parse_blocks("- a\n> b\n1. c\nplain")
    assert [b["type"] for b in blocks] == ["bullet", "quote", "numbered", "text"]
    assert parse_blocks("1. c")[0]["n"] == 1


def test_wrap_reflows_at_space():
    assert wrap_spans([{"text": "aaaa bbbb"}], 6) == [
        [{"text": "aaaa"}],
        [{"text": "bbbb"}],
    ]


def test_wrap_hard_breaks_long_word():
    assert wrap_spans([{"text": "abcdefgh"}], 4) == [
        [{"text": "abcd"}],
        [{"text": "efgh"}],
    ]


def test_wrap_keeps_style_across_split():
    assert wrap_spans([{"text": "aaaa bbbb", "style": {"strong"}}], 6) == [
        [{"text": "aaaa", "style": {"strong"}}],
        [{"text": "bbbb", "style": {"strong"}}],
    ]


def test_wrap_mixed_spans():
    assert wrap_spans([
        {"text": "aa", "style": None},
        {"text": "bb", "style": {"strong"}},
        {"text": "cc", "style": None},
    ], 3) == [
        [{"text": "aa", "style": None}, {"text": "b", "style": {"strong"}}],
        [{"text": "b", "style": {"strong"}}, {"text": "cc", "style": None}],
    ]


def test_blocks_task():
    assert parse_blocks("- [x] done\n- [ ] todo") == [
        {"type": "task", "checked?": True, "spans": [{"text": "done", "style": None}]},
        {"type": "task", "checked?": False, "spans": [{"text": "todo", "style": None}]},
    ]


def test_blocks_hr():
    assert [b["type"] for b in parse_blocks("---")] == ["hr"]
    assert [b["type"] for b in parse_blocks("* * *")] == ["hr"]


def test_blocks_table():
    assert parse_blocks("| a | b |\n|---|----:|\n| 1 | 2 |") == [
        {"type": "table", "rows": [["a", "b"], ["1", "2"]],
         "aligns": ["left", "right"]}
    ]


if __name__ == "__main__":
    import sys
    import traceback

    tests = [v for k, v in sorted(globals().items()) if k.startswith("test_") and callable(v)]
    failures = 0
    for fn in tests:
        try:
            fn()
            print(f"ok   {fn.__name__}")
        except Exception:
            failures += 1
            print(f"FAIL {fn.__name__}")
            traceback.print_exc()
    print(f"\n{len(tests) - failures}/{len(tests)} passed")
    sys.exit(1 if failures else 0)
