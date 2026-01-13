import Control.Applicative

main = do{liftA2 (\a b -> a ++ " " ++ b) (getLine)(getLine)}
