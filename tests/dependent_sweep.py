"""Extended dependent-type differential suite, including the regular decision tests."""
import random
import unittest

import dependent_differential as regular


class ExtendedDecisions(regular.DependentDecisions):
    def test_two_lag_periods(self):
        # Match both predecessors. The first component alone may have
        # recurred before the state did, especially with equal seeds.
        for modulus in range(2, 12):
            for a, b in ((0, 0), (1, 1), (0, 1), (modulus-1, 1)):
                state = (a, b)
                states = []
                while state not in states:
                    states.append(state)
                    x, y = state
                    state = (y, (x*x+y+1) % modulus)
                start = states.index(state)
                period = len(states)-start
                self.assertLessEqual(len(states), 32)
                source = f"""type family F (n :: Nat) :: Nat where
  F 0 = {a}
  F 1 = {b}
  F (k+2) = (F k*F k+F (k+1)+1)%{modulus}
"""
                for n in (10**24+3, 10**27+41, 10**32+20):
                    with self.subTest(modulus=modulus, seeds=(a, b), n=n):
                        expected = states[start + (n-start) % period][0]
                        query = f"F {n}"
                        result = self.compile_case(source, "--repl-kind="+query)
                        self.assertEqual(result.returncode, 0, result.stderr)
                        self.assertEqual(result.stdout.strip(), f"{query} :: Nat = {expected}")

    def test_joint_congruences(self):
        def powers(degree):
            return "+".join("*".join([x]*degree) for x in "abcd")

        for prime in (2, 3, 5, 7):
            for k in (1, 2, 4, 6):
                # x^k and x^(k+p-1) agree in F_p. For r=0 or r=p,
                # a=p and b=c=d=0 witness both equations over Nat.
                for r in (0, 1, prime-1, prime):
                    with self.subTest(prime=prime, exponent=k, residue=r):
                        self.decide(regular.TOKEN + f"""f :: ({powers(prime-1+k)}=={prime}*n,
      {powers(k)}=={prime}*m+{r}) => T a -> T b -> T c -> T d -> T n -> T m -> T 0 -> T 1
f _ _ _ _ _ _ t = t
""", r % prime != 0, "dependent index mismatch")

    def test_three_parameter_formulas(self):
        rng = random.Random(25200)
        for _ in range(12):
            base = "+".join(f"{rng.randint(1, 6)}*{term}" for term in ("a*b", "b*c", "c*c"))
            for delta in (0, 1):
                with self.subTest(base=base, delta=delta):
                    self.decide(regular.TOKEN + f"""type family F (x :: Nat) (y :: Nat) (z :: Nat) (n :: Nat) :: Nat where
  F a b c 0 = {base}
  F a b c (k+1) = (F a b c k * (k+2)*(k+2))/((k+1)*(k+1))
f :: T (F a b c n) -> T (({base})*(n+1)*(n+1)+{delta})
f t = t
""", delta == 0, "dependent index mismatch")

    def test_captured_higher_order_argument(self):
        for c in range(8):
            for delta in (0, 1):
                with self.subTest(c=c, delta=delta):
                    self.decide(regular.TOKEN + rf"""type family H (f :: (Nat -> Nat) -> Nat -> Nat) (a :: Nat) :: Nat where
  H f a = f (\x -> x+a+{c}) a
f :: T (H (\g b -> g (g b)) n) -> T (3*n+{2*c+delta})
f t = t
""", delta == 0, "dependent index mismatch")


if __name__ == "__main__":
    unittest.main()
