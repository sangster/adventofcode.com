-- | Helpers for debugging solutions in GHCi.
module Debug
    ( Parts
    , part1func
    , part2func
    , inputParser
    , parsedInput
    , embeddedInput
    ) where

import Data.ByteString (ByteString)
import Data.ByteString.UTF8 (toString)
import Data.Maybe (fromJust)


-- | The @parts@ tuple that every @DayDD@ module defines.
type Parts a = ( (a -> String, Maybe String)
               , (a -> String, Maybe String)
               , String -> a
               )

-- | Extract the solution function for Part 1.
part1func :: Parts a -> (a -> String)
part1func ((f, _), _, _) = f

-- | Extract the solution function for Part 2.
part2func :: Parts a -> (a -> String)
part2func (_, (f, _), _) = f

inputParser :: Parts a -> (String -> a)
inputParser (_, _, f) = f

-- | Parse a puzzle day's input.
parsedInput :: Parts a -> [(String, ByteString)] -> String -> a
parsedInput p inputs key = inputParser p $ embeddedInput inputs key

-- | The unparsed puzzle input.
embeddedInput :: [(String, ByteString)] -> String -> String
embeddedInput inputs key = toString $ fromJust (lookup key inputs)
