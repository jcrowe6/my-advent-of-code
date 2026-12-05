import sys
from time import time
from collections.abc import Callable

input_filename = sys.argv[1]

# data structure to load input into
buttons: list[Callable[[str], str]] = []


# buttons are functions which take a string and output a string
# will make button builder func which takes the button string and returns the function which does what it do
def button_func_builder(butstr: str) -> Callable[[str], str]:
    if butstr.isdecimal():

        def app(inp: str) -> str:
            if inp == "0":
                return butstr
            return inp + butstr

        return app
    if butstr[0] == "*":
        by = int(butstr[1:])

        def mult(inp: str) -> str:
            return str(int(inp) * by)

        return mult
    if butstr[0] == "/":
        by = int(butstr[1:])

        def div(inp: str) -> str:
            return str(int(inp) // by)

        return div
    if "->" in butstr:
        a, b = butstr.split("->")

        def replace(inp: str) -> str:
            return inp.replace(a, b)

        return replace
    if butstr == "oct":
        return lambda x: str(oct(int(x)))[2:]
    if butstr == "bksp":

        def back(inp: str) -> str:
            if len(inp) == 1:
                return "0"
            return inp[:-1]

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
def apply_each_and_store(curr_disp: str, n_presses: int):
    if n_presses == 3:
        return
    for button in buttons:
        result = button(curr_disp)
        uniques.add(result)
        apply_each_and_store(result, n_presses + 1)


apply_each_and_store(display, 0)
# print(uniques)
solution = sum(int(n) for n in uniques)
print(solution)
print(f"{(time() - st):.4f}s")
