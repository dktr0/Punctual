module String where

import Prelude ((<>))

namedFunction :: String -> String -> String
namedFunction fName x = fName <> "(" <> x <> ")"

namedBinaryFunction :: String -> String -> String -> String
namedBinaryFunction fName x y = fName <> "(" <> x <> "," <> y <> ")"
