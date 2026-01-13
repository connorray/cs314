foo list = case list of
    []  -> "empty list"
    [x] | x < 0 -> "negative singleton"
        | x >= 0 -> "non-neg singelton"
    _   -> "somehting else"

