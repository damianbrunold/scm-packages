# text-distance

How far apart are two strings? For "did you mean ...?" and fuzzy matching.

```scheme
(import (scheme base) (text distance))

(edit-distance "kitten" "sitting")                          ; => 3
(string-similarity "kitten" "sitting")                      ; => 4/7
(closest-strings "instal" '("update" "install" "list") 2)   ; => ("install")
```

The time grows with the product of the two lengths; compare names and lines
with it, not books.
