#!/usr/bin/env python3
"""Insert Lattice IP packaging attributes for ippackc."""

from __future__ import annotations

import argparse
import re
import sys
from pathlib import Path

DEFAULT_FEATURE = "tvai_usb_cnx"
LSC_ATTR = f"(* LSC_IP_SC_HT_{DEFAULT_FEATURE} *)"


def lsc_attr(feature: str) -> str:
    """Synthesis records this attribute and bitgen checks out license feature
    LSC_IP_SC_HT_<feature>: without it, no bitstream (or a ~4 h evaluation
    bitstream when the IP Evaluation strategy option is on)."""
    return f"(* LSC_IP_SC_HT_{feature} *)"


def find_module_start(text: str, top: str) -> int:
    match = re.search(rf"^module\s+{re.escape(top)}\b", text, re.MULTILINE)
    if not match:
        match = re.search(r"^module\s+\w+", text, re.MULTILINE)
    if not match:
        raise ValueError(f"module {top!r} not found")
    return match.start()


def find_module_end(text: str, top: str) -> int:
    start = find_module_start(text, top)
    after = text[start:]
    end = re.search(r"\);", after, re.MULTILINE)
    if not end:
        raise ValueError("module declaration terminator ');' not found")
    return start + end.end()


def _block_start(text: str, module_start: int) -> int:
    """Start of a module including the attribute lines directly above it."""
    start = module_start
    while start > 0:
        prev = text.rfind("\n", 0, start - 1) + 1
        if not text[prev:start].lstrip().startswith("(*"):
            break
        start = prev
    return start


def hoist_top(text: str, top: str) -> str:
    """Move the top module ahead of every other module.

    Only the text after the top module's port list is encrypted, and Yosys
    writes modules in name order, so without this most of the design stays
    readable.
    """
    first = re.search(r"^module\s+\w+", text, re.MULTILINE)
    top_start = find_module_start(text, top)
    if not first or first.start() == top_start:
        return text
    end = re.search(r"^endmodule\b[^\n]*\n?", text[top_start:], re.MULTILINE)
    if not end:
        raise ValueError(f"endmodule of {top!r} not found")
    block_start = _block_start(text, top_start)
    block_end = top_start + end.end()
    block = text[block_start:block_end]
    rest = text[:block_start] + text[block_end:]
    insert = _block_start(rest, first.start())
    return rest[:insert] + block.rstrip("\n") + "\n\n" + rest[insert:]


def wrap_rtl(
    text: str,
    top: str,
    *,
    encrypt: bool = True,
    feature: str = DEFAULT_FEATURE,
    tag_module: str | None = None,
) -> str:
    """tag_module: put the license attribute on this module instead of the top.
    It must be defined after the top's port list, i.e. inside the encrypted
    body, where it cannot be read or deleted. With the attribute in clear text
    above the top (the default), deleting that one line removes the license
    check: Radiant then builds a normal bitstream."""
    if encrypt and "`pragma protect begin" in text:
        raise ValueError("RTL already wrapped for IP packaging")

    if encrypt:
        text = hoist_top(text, top)

    attr = lsc_attr(feature)
    module_start = find_module_start(text, top)
    module_end = find_module_end(text, top)

    if tag_module is None or tag_module == top:
        text = text[:module_start] + f"`define SYNTHESIS\n{attr}\n" + text[module_start:]
        module_end += len("`define SYNTHESIS\n") + len(attr) + 1
    else:
        m = re.search(rf"^module\s+{re.escape(tag_module)}\b", text, re.MULTILINE)
        if not m:
            raise ValueError(f"tag module {tag_module!r} not found")
        if m.start() < module_end:
            raise ValueError(f"tag module {tag_module!r} must come after the top's port list")
        text = text[: m.start()] + f"{attr}\n" + text[m.start():]
        text = text[:module_start] + "`define SYNTHESIS\n" + text[module_start:]
        module_end += len("`define SYNTHESIS\n")

    if encrypt:
        protect_insert = "\n`pragma protect begin\n"
        text = text[:module_end] + protect_insert + text[module_end:]
        if "`pragma protect end" not in text:
            text = text.rstrip() + "\n`pragma protect end\n"
    return text


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--top", required=True, help="Top module name")
    encrypt_kwargs = {
        "dest": "encrypt",
        "default": True,
        "help": "Wrap RTL with `pragma protect for ippackc encryption (default: on)",
    }
    if hasattr(argparse, "BooleanOptionalAction"):
        parser.add_argument("--encrypt", action=argparse.BooleanOptionalAction, **encrypt_kwargs)
    else:
        parser.add_argument("--encrypt", action="store_true", **encrypt_kwargs)
        parser.add_argument("--no-encrypt", dest="encrypt", action="store_false")
    parser.add_argument("--feature", default=DEFAULT_FEATURE,
                        help="license feature suffix: LSC_IP_SC_HT_<feature> (default %(default)s)")
    parser.add_argument("--tag-module", default=None,
                        help="module that carries the license attribute (default: the top, in clear "
                             "text); give an inner module to keep it inside the encrypted body")
    parser.add_argument("rtl", type=Path, help="RTL file to modify in place")
    args = parser.parse_args()

    args.rtl.write_text(wrap_rtl(args.rtl.read_text(), args.top, encrypt=args.encrypt,
                                       feature=args.feature, tag_module=args.tag_module))
    print(f"Wrapped {args.rtl}", file=sys.stderr)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
