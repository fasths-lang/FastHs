"""Independent, executable contracts for the eleven FastHs whole-program workloads."""
from fractions import Fraction
from math import gcd, isqrt
import re

LIMIT = 32_000_000
MIN, MAX = -(1 << 63), (1 << 63)-1


def signed(z):
    return (z-MIN) % (1 << 64) + MIN


def x(i):
    return (73 + 7919*i) % 65521


def y(i):
    return (53 + 24593*i) % 131071


def collatz(n):
    # A checked finite certificate of descent to a previously solved value.
    distances = [None, 0]
    for start in range(2,n+1):
        seen, v = set(), start
        while v >= start:
            if v in seen or v > MAX:
                raise ArithmeticError("Collatz cycle or i64 overflow")
            seen.add(v)
            v = v//2 if v % 2 == 0 else 3*v+1
        distances.append(len(seen)+distances[v])
    return max(distances[1:])


def prime_count(n):
    # Count integers excluding multiples of primes up to sqrt(n) using
    # exact counts for distinct floor quotients of n.
    r = isqrt(n)
    keys = [n//i for i in range(1,r+1)] + list(range(n//r-1,0,-1))
    count = {i:i-1 for i in keys}
    for p in range(2,r+1):
        if count[p] != count[p-1]:
            for i in keys:
                if i < p*p:
                    break
                count[i] -= count[i//p]-count[p-1]
    return count[n]


def edit(n):
    # Shortest path on the edit grid. Keep both complete adjacent rows.
    a = [x(i) & 15 for i in range(n)]
    row = list(range(n+1))
    for j in range(n):
        nxt = [j+1]
        b = y(j) & 15
        for i,v in enumerate(a):
            nxt.append(min(nxt[i]+1, row[i+1]+1, row[i]+(v != b)))
        row = nxt
    return row[-1]


def sorted_checksum(n):
    # Sum the arithmetic series of ranks for each key, including repeats.
    q,r = divmod(n,65521)
    counts = [q]*65521
    for i in range(r):
        counts[x(i)] += 1
    rank, checksum = 0, 0
    for key,k in enumerate(counts):
        checksum += key*(k*(2*rank+k+1)//2)
        rank += k
    return signed(checksum)


def rounded(q):
    # One rounding per source operation. All intermediate values here
    # are finite. CPython rounds rational quotients to nearest binary64.
    return Fraction.from_float(float(q))


def integral(n):
    step, acc = rounded(Fraction(1,n)), Fraction(0)
    for i in range(n):
        point = rounded(Fraction(2*i+1,2)*step)
        denominator = rounded(1+rounded(point*point))
        acc = rounded(acc+rounded(4/denominator))
    return int(rounded(10**9*rounded(acc*step)))


def answer(job,n):
    if not 1 <= n <= LIMIT or (job == 6 and n > 1024):
        raise ValueError("invalid size")
    if job == 0:
        return collatz(n)
    if job == 1:
        return sum(gcd(x(i)+1,y(i)+1) for i in range(n))
    if job == 2:
        return prime_count(n)
    if job == 3:
        return sum(x(i)*y(i) for i in range(n))
    if job == 4:
        return sum(1+x(i)%256 for i in range(n))
    if job == 5:
        return edit(n)
    if job == 6:
        # 1^T A B 1 in mathematical integers. The largest possible sum
        # 31^2 * 1024^3 is below 2^53, including all nonnegative partial sums.
        return sum(sum(x(i*n+k)%32 for i in range(n)) *
                   sum(y(k*n+j)%32 for j in range(n)) for k in range(n))
    if job == 7:
        return sorted_checksum(n)
    if job == 8:
        return integral(n)
    if job == 9:
        return sum(v*v+3 for v in map(x,range(n)) if v%4)
    if job == 10:
        # Count a_i = 3*i+1 strictly below the query, without a binary search.
        return sum(((7919*i+73)%(3*n)+1)//3 for i in range(n))
    raise ValueError("invalid workload")


def observation(stdout="", error=None):
    return {"status": "trap" if error is not None else "returned",
            "stdout_hex": stdout.encode().hex(),
            "stderr_hex": ((error+"\n").encode().hex() if error is not None else ""),
            "exit_code": int(error is not None)}


def case(argv):
    # Ordinary inputs use canonical i64 decimals. The other strings below
    # are explicit malformed input probes, not a model of the entire Read class.
    argv = list(map(str,argv))
    numbers = []
    for i in range(2):
        if len(argv) <= i:
            spec = observation(error="(!!): index too large" if i else "head: empty list")
            break
        if argv[i] in {"bad", "", "2x", "+1"}:
            spec = observation(error="read: no parse: "+argv[i])
            break
        if not re.fullmatch(r"(0|-?[1-9][0-9]*)",argv[i]) or not MIN <= int(argv[i]) <= MAX:
            raise ValueError("argument outside the specified decimal grammar")
        numbers.append(int(argv[i]))
    else:
        try:
            value = answer(*numbers)
        except ValueError as error:
            if str(error) not in {"invalid size","invalid workload"}:
                raise
            spec = observation(error=str(error))
        else:
            spec = observation(str(value)+"\n")
    return {"argv":argv,"inputs":[],"expected":spec}


def suite(sizes,guarded):
    if not sizes or any(type(n) is not int or not 1 <= n <= 1024 for n in sizes):
        raise ValueError("expected common sizes in 1..1024")
    probes = [(job,n) for job in range(11) for n in sizes]
    probes += [(), (1,), ("bad",2), (0,"2x"), (0,"+1"), (0,""), (11,1), (-1,1), (1,7,"ignored")]
    if guarded:
        probes += [(job,0) for job in range(11)]
        probes += [(job,-1) for job in range(11)]
        probes += [(job,LIMIT+1) for job in range(11)]
        probes += [(6,1025),(6,MAX),(0,MIN),(11,0)]
    return [case(args) for args in probes]


def guarded_source(text):
    # Preserve the frozen timing source. Force the workload only inside
    # the valid branch so eager evaluation of IO arguments cannot bypass it.
    original = 'then panic "invalid size" else return ()\n  printInt (case job of'
    if text.count(original) != 1:
        raise ValueError("unexpected shape of benchmark entry")
    return text.replace(original, 'then panic "invalid size" else printInt (case job of')
