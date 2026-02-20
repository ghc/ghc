module DwarfStrSection where

-- A simple module to test DWARF .debug_str string deduplication.
-- When compiled with -g, the compiler should emit a .debug_str section
-- for the strings that can repeat, referenced via DW_FORM_strp, and write
-- labels (linkage names and block names) inline.

foo :: Int -> Int
foo x = x + 1

bar :: Int -> Int
bar x = x * 2

-- The case continuation gives baz a nested block, and so a
-- DW_TAG_lexical_block with a name.
baz :: [Int] -> Int
baz xs = case xs of
  []    -> 0
  (y:_) -> foo y
