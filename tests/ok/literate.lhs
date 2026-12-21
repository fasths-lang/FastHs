Literate Haskell (H2010 Section 10.4) testing Bird-track, LaTeX blocks, and .lhs imports.

> module LiterateTest where
> import Prelude
> import Data.Char (generalCategory)
> import StrictH2010Support.TexLit ((⊗), μ)

\begin{code}
  ν :: Int
  ν = μ ⊗ 1
\end{code}

Now run main with Bird tracks:

> main :: IO ()
> main = withRegion 1048576 $ do
>   print (μ, ν)
>   putStrLn "你好λ"
>   print (generalCategory 'μ')
