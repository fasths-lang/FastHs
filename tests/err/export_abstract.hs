-- FLAGS: -iok
module ExportAbstractErr where
import ModuleSupport.Core

main :: IO ()
main = printInt (reveal (Secret 1))
