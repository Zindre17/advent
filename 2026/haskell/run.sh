mkdir -p bin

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
ghc -O2 day3.hs -o bin/day3 -outputdir obj/day3 && ./bin/day3 day3.input

echo
echo Day4
ghc -O2 day4.hs -o bin/day4 -outputdir obj/day4 && ./bin/day4 day4.input

echo
echo Day5
ghc -O2 day5.hs -o bin/day5 -outputdir obj/day5 && ./bin/day5 day5.input

echo
echo Day6
ghc -O2 day6.hs -o bin/day6 -outputdir obj/day6 && ./bin/day6 day6.input

echo
echo Day7
ghc -O2 day7.hs -o bin/day7 -outputdir obj/day7 && ./bin/day7 day7.input

echo
echo Day8
ghc -O2 day8.hs -o bin/day8 -outputdir obj/day8 && ./bin/day8 day8.input

echo
echo Day9
ghc -O2 day9.hs -o bin/day9 -outputdir obj/day9 && ./bin/day9 day9.input

echo
echo Day10
ghc -O2 day10.hs -o bin/day10 -outputdir obj/day10 && ./bin/day10 day10.input

echo
echo Day11
ghc -O2 day11.hs -o bin/day11 -outputdir obj/day11 && ./bin/day11 day11.input
