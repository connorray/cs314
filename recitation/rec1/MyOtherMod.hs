module MyOtherMod where
import MyMod  --Also, "import MyMod (foo, bar)" would work here.
func1 n = bar (+ 1) n
func2 n = bar foo n
