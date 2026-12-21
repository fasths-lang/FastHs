data Color = Blue | Green deriving Enum
main = printInt (fromEnum (succ Green))
