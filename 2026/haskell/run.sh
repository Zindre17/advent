echo
echo
echo Advent of Code 2026 - solved with Haskell
echo -----------------------------------------

echo
echo Day1
runghc day1.hs day1.input

echo
echo Day2
runghc day2.hs day2.input

echo
echo Day3
ghc -O2 day3.hs -o bin/day3 && ./bin/day3 day3.input
