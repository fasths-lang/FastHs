-- FLAGS: -iok
module ImportMissingErr where
import ModuleSupport.Core (nonexistent)

main :: IO ()
main = printInt 0
