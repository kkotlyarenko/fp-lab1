#!/usr/bin/env python3
"""Traditional-language comparison solution for Project Euler #8 and #22.

- #8: maximum product of 13 adjacent digits in the provided 1000-digit number
- #22: total of name scores from names.txt

This file is not used by the OCaml build; it's for report/comparison.
"""

from __future__ import annotations

from pathlib import Path


def euler8_max_product(k: int, digits: str) -> int:
    ds = [int(c) for c in digits if c.isdigit()]
    best = 0
    for i in range(0, len(ds) - k + 1):
        p = 1
        ok = True
        for j in range(k):
            d = ds[i + j]
            if d == 0:
                ok = False
                break
            p *= d
        if ok and p > best:
            best = p
    return best


def name_value(name: str) -> int:
    total = 0
    for c in name.upper():
        if "A" <= c <= "Z":
            total += ord(c) - ord("A") + 1
    return total


def euler22_total(names_txt: str) -> int:
    names = [n.strip('"') for n in names_txt.strip().split(",") if n.strip()]
    names.sort()
    return sum((i + 1) * name_value(n) for i, n in enumerate(names))


def main() -> None:
    root = Path(__file__).resolve().parents[1]
    names_txt = (root / "names.txt").read_text(encoding="utf-8")

    thousand_digits = (root / "lib" / "data_euler8.ml").read_text(encoding="utf-8")
    # Extract the raw digits block from the OCaml multiline string
    digits_block = thousand_digits.split("{|", 1)[1].split("|}", 1)[0]

    print("Euler #8:", euler8_max_product(13, digits_block))
    print("Euler #22:", euler22_total(names_txt))


if __name__ == "__main__":
    main()
