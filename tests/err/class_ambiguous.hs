class Seed a where
  seed :: a

instance Seed () where
  seed = ()

inferred x = const x seed
main = printInt (inferred 1)
