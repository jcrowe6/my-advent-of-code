import sys
from time import time

input_filename = sys.argv[1]

# data structure to load input into
seed = None
start = None
length = None

with open(input_filename) as f:
    seed, rawstart, rawlen = tuple(x.split(":")[1].strip() for x in f.readlines())
    start = int(rawstart)
    length = int(rawlen)


st = time()

needed_len = start + length - 1

curr_str = seed
N = 1
while len(curr_str) < needed_len:
    substr = curr_str[N - 1 : N - 1 + N]
    substr = substr[::-1]
    curr_str = curr_str + substr
    # print(curr_str)
    N += 1

solution = curr_str[start - 1 : start - 1 + length]
print(solution)
print(f"{(time() - st):.4f}s")
