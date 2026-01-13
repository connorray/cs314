import Data.List
import Data.Complex
import Data.Maybe
data NumTs = RealNum Double | ComplexNum Double Double deriving(Eq, Show)

func1x = 
    filter (< 20)
    .catMaybes
    .map (\s -> (helpf s))


helpf :: NumTs -> (Maybe Double)
helpf (RealNum r) = (Just r)
helpf _           = Nothing
