In ghci execute `:l point_free.hs`

Examples:
```
ghci> convert "\\x -> get (NBT x)"
"Pipe NBT get"
ghci> convert "\\x -> gt t (get x)"
"Pipe get (gt t)"
ghci> convert "\\f g x y->g (f x y)"
"Pipe (Flip Pipe Pipe) Flip"
ghci> convert "\\x->(f g) x"
"f g"
ghci> convert "\\f g x->(f x) (g x)"
"Flip (Pipe2 Id)" 
```