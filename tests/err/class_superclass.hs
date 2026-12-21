class Root a
class Root a => Branch a
instance Root a => Root [a]
instance Branch [a]

main = printInt 0
