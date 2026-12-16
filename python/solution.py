import abc
import re
import __main__
from pathlib import Path
from typing import Optional
from typing import Union

import colorama

YEAR_PATTERN = r"\/(\d{4})\/"


class Solution(abc.ABC):
    @abc.abstractmethod
    def __init__(self, day: int) -> None:
        colorama.init()
        self.day = day
        self.example = None
        self.examples = None
        self.curr_examples = 0

    def part1(self) -> Union[str, int]:
        raise NotImplementedError("Not implemented")

    def part2(self) -> Union[str, int]:
        raise NotImplementedError("Not implemented")

    def read_input(self) -> list[str]:
        lines = self._read_input()
        if self.examples:
            line = lines[self.curr_examples]
            self.curr_examples += 1
            return [line]
        else:
            return lines

    def _read_input(self) -> list[str]:
        if self.example:
            file_type = f"example-{self.example}"
        elif self.examples:
            file_type = f"examples"
        else:
            file_type = "input"

        file_path = Path(__main__.__file__)

        year_match = re.search(YEAR_PATTERN, str(file_path))
        if not year_match:
            print(f"Year not found in path: {file_path}")
            exit(1)

        year = year_match.group(1)
        path = (file_path.parent.parent.parent / f"inputs/{year}/day-{self.day:02}-{file_type}.txt").resolve()

        with open(path, "r") as f:
            all_lines = f.read().strip()
            return [r.strip() for r in all_lines.splitlines()]

    def read_int_input(self) -> list[int]:
            return [int(i) for i in self.read_input()]

    def run(self, example: Optional[int] = None, examples: Optional[bool] = False):
        self.example = example
        self.examples = examples

        num_runs = len(self._read_input()) if self.examples else 1

        for _ in range(num_runs):
            part = None
            results = None
            example_string = None

            try:
                results = self.part2()
                part = 2
            except NotImplementedError:
                pass

            if not part:
                try:
                    results = self.part1()
                    part = 1
                except NotImplementedError:
                    pass

            if part:
                if self.example:
                    example_string = f"example {self.example} "
                elif self.examples:
                    example_string = f"examples {self.curr_examples} "
                else:
                    example_string = ""

                print(f"{colorama.Fore.LIGHTBLACK_EX}Day {self.day} part {part} {example_string}results:{colorama.Fore.RESET}")
                print(f"{colorama.Fore.RED}{results}{colorama.Fore.RESET}")
            else:
                print(f"{colorama.Fore.LIGHTBLACK_EX}Day {self.day} not done{colorama.Fore.RESET}")
