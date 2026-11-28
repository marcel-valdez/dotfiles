from __future__ import annotations

from tmux_notify.sanitize import sanitize_text, sanitize_title


def test_preserves_valid_sgr_and_utf8() -> None:
    raw = "\x1b[31;1mError\x1b[0m: café 🚀"
    assert sanitize_text(raw) == raw

    truecolor = "\x1b[38;2;255;128;0mwarn\x1b[38:2::10:20:30m!\x1b[0m"
    assert sanitize_text(truecolor) == truecolor


def test_strips_osc_dsr_clear_screen_and_control_chars() -> None:
    raw = "A\x1b[6nB\x1b[2JC\x1b]0;evil\x07D\x1b]52;c;abc\x1b\\E\x00\x07\x08\r\n\tF"
    assert sanitize_text(raw) == "ABCDE\n    F"


def test_strips_vt_two_char_charset_dcs_c1_and_normalizes_cr_del() -> None:
    raw = (
        "one\r"
        "two\x1bc"
        "\x1b7\x1b8\x1bM\x1b(B"
        "\x1bP1$q\x1b\\"
        "\x1b]0;unterminated"
    )
    assert sanitize_text(raw) == "one\ntwo"

    assert sanitize_text("hi\x7fthere\x9b2J\x85end") == "hithereend"
    assert sanitize_text("lone\x1b") == "lone"


def test_sanitize_title_collapses_newlines() -> None:
    assert sanitize_title("Line1\r\nLine2\x1b[6n") == "Line1 Line2"
    assert sanitize_title("  \t\r\n  ") == ""
    assert sanitize_title("  Alpha\t\n  Beta  ") == "Alpha Beta"
