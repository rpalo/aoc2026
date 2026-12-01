"""
Day 1: Dusty Shed
"""

import sys
from collections import Counter

infile = sys.argv[1]

with open(infile) as f:
    c = Counter(f.readlines())

total = 1
commons = c.most_common()
for v in commons[:3]:
    print(v)
    total *= int(v[0].strip())
print(total)

total = 1
for v in commons[-3:]:
    print(v)
    total *= int(v[0].strip())
print(total)
