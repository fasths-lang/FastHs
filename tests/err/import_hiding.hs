-- FLAGS: -iok
module ImportHidingErr where
import ModuleSupport.Core hiding (reveal)

main :: IO ()
main = printInt (reveal (mkSecret 1))
