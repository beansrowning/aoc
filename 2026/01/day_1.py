"""
AoC 2026 Day 1
Sean Browning
"""
from collections import Counter
from math import prod
from pathlib import Path

DATA_DIR = Path("data")
SAMPLE_DIR = Path("sample")

DATA_FILE = DATA_DIR / "2026_01"
SAMPLE_FILE = SAMPLE_DIR / "2026_01"

try:
    with DATA_FILE.open("r") as fp:
        input_data = [line.strip() for line in fp.readlines()]
except FileNotFoundError as exc:
    raise FileNotFoundError("Download the day 1 data file!") from exc

try:
    with SAMPLE_FILE.open("r") as fp:
        sample_data = [line.strip() for line in fp.readlines()]
except FileNotFoundError as exc:
    raise FileNotFoundError("Download the day 1 sample file!") from exc


# === Part 1 =============================================

# Sample
sample_counts = Counter(sample_data)

print(prod(int(val) for val, _ in sample_counts.most_common(3)))

# Answer
input_counts = Counter(input_data)
ans = prod(int(val) for val, _ in input_counts.most_common(3))

print(ans)


# === Part 2 =============================================
ans2 = prod(int(val) for i, (val, _) in enumerate(reversed(input_counts.most_common())) if i < 3)

print(ans2)