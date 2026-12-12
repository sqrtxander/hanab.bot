module Game.Functions (copiesOfRank) where

copiesOfRank :: Int -> Int
copiesOfRank 1 = 3
copiesOfRank 5 = 1
copiesOfRank r
    | r >= 2 && r <= 4 = 2
    | otherwise = 0

