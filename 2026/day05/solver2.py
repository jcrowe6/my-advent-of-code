import sys
from time import time
from collections.abc import Callable
import sys

sys.setrecursionlimit(5000)

input_filename = sys.argv[1]

# data structure to load input into
buttons: list[Callable[[str], str]] = []


# buttons are functions which take a string and output a string
# will make button builder func which takes the button string and returns the function which does what it do


def check_diff(old_val: str, new_val: str) -> tuple[str, bool]:
    if len(new_val) > 4:
        return (old_val, True)
    if old_val == new_val:
        return (new_val, True)
    return (new_val, False)


# now the returned func returns a tuple (newvalue, maxed)
# maxed is a bool that is True iff the requested button press did nothing
# either as it would have sent the number to be more than 4 long
# or if it simply is a nop (replaces, bksps, etc)
def button_func_builder(butstr: str) -> Callable[[str], tuple[str, bool]]:
    if butstr.isdecimal():

        def app(inp: str) -> tuple[str, bool]:
            if inp == "0":
                return butstr, False
            new = inp + butstr
            return check_diff(inp, new)

        return app
    if butstr[0] == "*":
        by = int(butstr[1:])

        def mult(inp: str) -> tuple[str, bool]:
            new = str(int(inp) * by)
            return check_diff(inp, new)

        return mult
    if butstr[0] == "/":
        by = int(butstr[1:])

        def div(inp: str) -> tuple[str, bool]:
            new = str(int(inp) // by)
            return check_diff(inp, new)

        return div
    if "->" in butstr:
        a, b = butstr.split("->")

        def replace(inp: str) -> tuple[str, bool]:
            new = inp.replace(a, b)
            return check_diff(inp, new)

        return replace
    if butstr == "oct":

        def octit(inp: str) -> tuple[str, bool]:
            new = str(oct(int(inp)))[2:]
            return check_diff(inp, new)

        return octit

    if butstr == "bksp":

        def back(inp: str) -> tuple[str, bool]:
            if len(inp) == 1:
                return "0", True
            new = inp[:-1]
            return check_diff(inp, new)

        return back


with open(input_filename) as f:
    for line in f.readlines():
        butstrs = line.split()
        # print(butstrs)
        for butstr in butstrs:
            inside = butstr[1:-1]
            buttons.append(button_func_builder(inside))


st = time()

# print(buttons)
uniques = set(["0"])

display = "0"


# dfs
# ooooo there's a loopski.
def apply_each_and_store(curr_disp: str):
    for button in buttons:
        result, maxed = button(curr_disp)
        new = result not in uniques
        uniques.add(result)
        # print(button, curr_disp, result, maxed, new)
        # print(len(uniques))
        if not maxed and new:
            apply_each_and_store(result)


apply_each_and_store(display)
# print(uniques)
solution = sum(int(n) for n in uniques)
print(solution)
print(f"{(time() - st):.4f}s")
