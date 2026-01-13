data Color = Red | Green | Blue | Black deriving (Eq, Show)
data Width = Thin | Medium | Thick deriving (Eq, Show)
data LineStyle = Solid | Dashed | Dotted | Wavy deriving (Eq, Show)

data BorderStyle  = BorderStyle {invisible :: Bool,
                                 color :: Color,
                                 width :: Width,
                                 lineStyle :: LineStyle }

thin_red = BorderStyle { invisible = False, 
                         color = Red, 
                         width = Thin, 
                         lineStyle = Solid }

thick_green = BorderStyle { invisible = False, 
                            color = Green, 
                            width = Thick, 
                            lineStyle = Wavy }

check_green_wavy x | (color x == Green) && (lineStyle x == Wavy) = True
                   | otherwise = False
