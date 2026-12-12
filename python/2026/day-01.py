import math
from collections import Counter
from functools import reduce
from operator import mul
from typing import Union

from solution import Solution


class Day1(Solution):

    def __init__(self) -> None:
        super().__init__(1)

    def part1(self) -> Union[str, int]:
        inputs = self.read_int_input()
        counter = Counter()
        for input in inputs:
            counter[input] += 1

        most_common = [c[0] for c in counter.most_common(3)]

        return math.prod(most_common)


    # def part2(self) -> Union[str, int]:


if __name__ == "__main__":
    Day1().run(1)
