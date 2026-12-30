"""Fixed inputs and independent oracles for the paired FastHs performance suite."""
from dataclasses import dataclass
from functools import lru_cache

# Cached outputs of the independent interpreters below. Check them with
# "python3 -B -m bench.perf.workloads" when changing these large inputs.
LARGE_ANSWERS = {
    "adt": {1_500_000: 527, 1_500_003: 527},
    "mir": {75_000_000: 1_605_937_703_488_867_485, 75_000_003: 1_605_937_826_713_880_989},
}


@dataclass(frozen=True)
class Sample:
    stdin: bytes
    stdout: bytes


def sample(value, answer):
    return Sample(f"{value}\n".encode(), f"{answer}\n".encode())


@dataclass(frozen=True)
class Case:
    program: str
    name: str
    probe: Sample
    timed: Sample


def weighted(n):
    # Sum by residue classes, independently of the generated countdown loop.
    return sum(r * (k * r + 7 * k * (k - 1) // 2)
               for r in range(1, 7) for k in [(n - r) // 7 + 1])


def collatz(n):
    lengths = {1: 0}
    best = 0
    for start in range(2, n + 1):
        x, steps = start, 0
        while x not in lengths:
            x = x // 2 if x % 2 == 0 else 3 * x + 1
            steps += 1
        lengths[start] = steps + lengths[x]
        best = max(best, lengths[start])
    return best


def mir(n):
    total = 0
    for i in range(n + 3, 3, -1):
        y = (total & 255) * 5
        total += i * y * (3 if i < y else 1) + (i ^ 17)
    return total


def bounds(n):
    def term(i):
        return b"0123456789abcdef"[i % 16] + 2 * (1024 - i % 1024)
    blocks, tail = divmod(n, 1024)
    return blocks * sum(map(term, range(1024))) + sum(map(term, range(1, tail + 1)))


def lists(n):
    return 40 * 3 * (n // 2) * (n // 2 + 1)


def fibonacci(n):
    a, b = 0, 1
    for _ in range(n):
        a, b = b, a + b
    return a


def layout(mode, n, rounds):
    if mode <= 4:
        period = (4, 2, 2, 256, 256)[mode]
        full, tail = divmod(n, period)
        one = full * sum(range(period)) + sum(range(tail))
    else:
        one = n * (n - 1) // 2 * (6 if mode in (6, 8) else 1)
    return sample(f"{mode} {n} {rounds}", one * rounds)


def serial(mode, n, rounds):
    def squares(x):
        return x * (x + 1) * (2 * x + 1) // 6

    # Filtering tests bit 16 of a squared integer times an odd multiplier.
    # Adding 2^16 leaves that bit unchanged. Count two complete periods
    # once per input, then check only the tail and the final accepted value.
    def keep(v):
        return not (v * v * 6364136223846793005 & 65536)

    period = 65536
    full, tail = divmod(n, period)
    common = full * sum(keep(v) for v in range(period)) if mode == 7 else 0

    def one(i):
        if mode == 0:
            return (2 * i + n - 1) * n // 2
        if mode == 1:
            return i
        if mode == 2:
            return i + n - 1
        if mode == 3:
            return 0
        if mode == 4:
            return (n + 1) * 3 + i * n * (n + 1) // 2 + n * (n - 1) * (n + 1) // 6
        if mode == 5:
            return (n - i) * (n + i - 1) // 2
        if mode == 6:
            return squares(i + n - 1) - squares(i - 1) + 4 * n
        last = next(v for v in range(i + n - 1, i - 1, -1) if keep(v))
        return common + sum(keep(v) for v in range(i, i + tail)) + last

    total = sum(one(i) for i in range(1, rounds + 1))
    return sample(f"{mode} {n} {rounds}", (total + 2**63) % 2**64 - 2**63)


@lru_cache(maxsize=None)
def cases(suite):
    """Use short probes under instrumentation and larger native timing inputs."""
    if suite == "smoke":
        return tuple(c for c in cases("pr") if c.name in ("adt", "loop", "mir", "byte", "private"))
    if suite not in ("pr", "full"):
        raise ValueError("unknown suite")
    result = []
    for tail in (0, 3) if suite == "full" else (0,):
        def add(program, name, probe, timed):
            result.append(Case(program, name + ("-tail" if tail else ""), probe, timed))

        for program, oracle, size, large in (
                ("loop", weighted, 65536, 100_000_000), ("adt", collatz, 4096, 1_500_000),
                ("mir", mir, 16384, 75_000_000), ("fib", fibonacci, 21, 36),
                ("lists", lists, 4096, 120000), ("bounds", bounds, 65536, 180_000_000)):
            n, m = size + tail, large + tail
            answer = LARGE_ANSWERS[program][m] if program in LARGE_ANSWERS else oracle(m)
            add(program, program, sample(n, oracle(n)), sample(m, answer))
        for mode, name in enumerate(("private", "empty")):
            def boxes(n):
                return sample(f"{mode} {n}", n * (n + 13) if mode == 0 else n * (n + 3) // 2)
            add("memory", name, boxes(8192 + tail), boxes(200_000_000 + tail))
        for mode, (name, rounds) in enumerate((
                ("enum", 1400), ("bool", 3000), ("int-bool", 2800), ("byte", 5400),
                ("int-byte", 2900), ("aos-x", 1100), ("aos-xyz", 1100),
                ("soa-x", 1200), ("soa-xyz", 650))):
            if suite == "full" or mode in (3, 6):
                add("layouts", name, layout(mode, 4096 + tail, 8), layout(mode, 200000 + tail, rounds))
        for mode, (name, rounds) in enumerate((
                ("sum", 9000), ("min", 1900), ("max", 1900), ("zip", 2500),
                ("scan", 3000), ("prefix", 1900), ("shared", 3000), ("filter", 360))):
            if suite == "full" or mode in (0, 7):
                add("serial", name, serial(mode, 4096 + tail, 8),
                    serial(mode, 131072 + tail, rounds))
    return tuple(result)


if __name__ == "__main__":
    for name, oracle in (("adt", collatz), ("mir", mir)):
        for n, expected in LARGE_ANSWERS[name].items():
            if oracle(n) != expected:
                raise ValueError(f"wrong cached result for {name}({n})")
    print("All cached performance oracles matched.")
