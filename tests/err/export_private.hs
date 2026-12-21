-- FLAGS: -iok
module ExportPrivateErr where
import ModuleSupport.Core

main :: IO ()
main = printInt privateHelper
