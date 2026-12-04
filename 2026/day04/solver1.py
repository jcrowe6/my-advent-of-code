import sys
from time import time

input_filename = sys.argv[1]

# data structure to load input into
barcodes = []

with open(input_filename) as f:
    for line in f.readlines():
        # load line into data structure
        barcodes.append(line.strip())

st = time()

# idea..
# width from 1 til we hit solution
# init empty map for idx to color
# scan the code in width chunks
# for each non ? char in the chunk check
# if its chunk_idx is in map does it match the color thats in there
# if not, break and try next width
# first width to make it through the str is the min


def does_width_work(width, code):
    chunkIdx_to_color = {}
    for c0 in range(0, len(code), width):
        chunk = code[c0 : c0 + width]
        # print(chunk)
        for ci in range(min(width, len(chunk))):
            char = chunk[ci]
            if char != "?":
                if ci not in chunkIdx_to_color:
                    chunkIdx_to_color[ci] = char
                else:
                    if chunkIdx_to_color[ci] != char:
                        return False
    return True


totalWidth = 0

for code in barcodes:
    width = 1
    # print(code)
    while not does_width_work(width, code):
        width += 1
    # print(code, width)
    totalWidth += width

# print(barcodes)

solution = totalWidth
print(solution)
print(f"{(time() - st):.4f}s")
