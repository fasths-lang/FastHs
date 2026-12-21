Standalone LaTeX-style literate Haskell module.

\begin{code}
module StrictH2010Support.TexLit ((⊗), μ) where

import Prelude

(⊗) :: Int -> Int -> Int
a ⊗ b = a * b + 1

μ :: Int
μ = 6 ⊗ 7
\end{code}
