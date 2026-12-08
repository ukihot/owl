"""GREEN と REFACTOR 後の割り当て量（Allocated）を比べる（実行時間は tasty-bench の --baseline が比べる）。

使い方：python bench/compare.py bench/green.csv bench/refactor.csv [許容する増加率 %]
Peak Memory はプロセス全体の最大値なので比べない。
"""

import csv
import sys


def allocated(path):
    with open(path, newline="", encoding="utf-8") as f:
        return {row["Name"]: int(row["Allocated"]) for row in csv.DictReader(f)}


def main():
    before, after = allocated(sys.argv[1]), allocated(sys.argv[2])
    limit = float(sys.argv[3]) if len(sys.argv) > 3 else 5.0
    worse = []
    for name in sorted(before.keys() & after.keys()):
        b, a = before[name], after[name]
        change = (a - b) * 100 / b if b else 0.0
        mark = "WORSE" if change > limit else ""
        print(f"{change:+7.1f}%  {b:>12,} -> {a:>12,}  {name} {mark}")
        if mark:
            worse.append(name)
    for name in sorted(before.keys() ^ after.keys()):
        print(f"  (片方だけ) {name}")
    if worse:
        print(f"割り当て量が {limit}% を超えて増えた：{len(worse)} 件")
        sys.exit(1)


main()
