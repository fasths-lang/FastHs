module Main where
newtype T (n :: Nat) = T Int

type family Fib (n :: Nat) :: Nat where
  Fib 0 = 0
  Fib 1 = 1
  Fib (k+2) = Fib (k+1) + Fib k
type family State (a :: Nat) (n :: Nat) :: Nat where
  State a 0 = 2
  State a 1 = a
  State a (k+2) = ((k+1)*State a (k+1)+State a k*State a k+a)%1009
bad :: T (Fib (n+4)) -> T (2*Fib (n+1)+2*Fib n)
bad t = t
main :: IO ()
main = return ()
