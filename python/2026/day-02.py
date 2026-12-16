import math
from collections import Counter
from functools import reduce
from operator import mul
from typing import Union

from solution import Solution


class Day2(Solution):
    color_map = {
       "r": 0,
        "o": 1,
        "y": 2,
        "g": 3,
        "b": 4,
        "v": 5
    }

    def __init__(self) -> None:
        super().__init__(2)

    def part1(self) -> Union[str, int]:
        inputs = self.read_input()[0]
        curr_block_index = 0
        curr_index = 0

        for input in inputs:
            input_block_index = self.color_map[input]
            if curr_block_index < input_block_index:
                curr_index += (input_block_index - curr_block_index)
            elif curr_block_index >= input_block_index:
                curr_index = curr_index + len(self.color_map) - (curr_block_index - input_block_index)
            curr_block_index = int(curr_index % len(self.color_map))

        # print(f"inputs {inputs}")
        return curr_index


    # def part2(self) -> Union[str, int]:
    #     return ""


if __name__ == "__main__":
    Day2().run()
