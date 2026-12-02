"""
Day 2: Fulminating Farmland
"""

from collections import Counter

STEPS = {
    "r": {"o": 1, "y": 2, "g": 3, "b": 4, "v": 5, "r": 6},
    "o": {"y": 1, "g": 2, "b": 3, "v": 4, "r": 5, "o": 6},
    "y": {"g": 1, "b": 2, "v": 3, "r": 4, "o": 5, "y": 6},
    "g": {"b": 1, "v": 2, "r": 3, "o": 4, "y": 5, "g": 6},
    "b": {"v": 1, "r": 2, "o": 3, "y": 4, "g": 5, "b": 6},
    "v": {"r": 1, "o": 2, "y": 3, "g": 4, "b": 5, "v": 6},
}


def steps(script):
    total = 0
    current = "r"
    for c in script:
        total += STEPS[current][c]
        current = c
    return total


def max_steps(script):
    counts = Counter(script)
    total = counts["r"] * 6
    total += counts["v"] * 6 - 1
    total += counts["b"] * 6 - 1
    total += counts["g"] * 6 - 1
    total += counts["y"] * 6 - 1
    total += counts["o"] * 6 - 1
    for c in "oygbvr":
        if not counts[c]:
            total += 1
        else:
            break
    return total


assert steps("roygbv") == 11
assert steps("vbgyor") == 30
assert steps("vvvvvv") == 35

assert max_steps("vrvbvg") == 33
assert max_steps("groovyyoyo") == 55
assert max_steps("roygbvroygbvroygbv") == 103

with open("../data/day2.txt") as f:
    script = f.read().strip()
    print(steps(script))
    print(max_steps(script))
