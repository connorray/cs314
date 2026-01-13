data BorderStyle = Invisible | Visible Width Color LineStyle

data Width = Thin | Medium | Thick
data Color = Red | Green | Blue | Black
data LineStyle = Solid | Dashed | Dotted | Wavy

thin_red = Visible Thin Red Solid

isWavyGreen (Visible _ Green Wavy) = True
isWavyGreen _ = False

