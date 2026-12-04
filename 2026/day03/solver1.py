import sys
from time import time

input_filename = sys.argv[1]

# data structure to load input into
rows = []

with open(input_filename) as f:
    for line in f.readlines():
        rows.append([c for c in line.strip()])

st = time()

# just solve it
# for all pairs of trees in each row, they are some horizontal dist dx apart
# check on the row dx rows below current (if that row exists) if theres matching trees there -> square +1

nsquares = 0
for ri, row in enumerate(rows):
    for ci1, char1 in enumerate(row):
        if char1 != "#":
            continue
        for ci2 in range(ci1 + 1, len(row)):
            char2 = row[ci2]
            if char2 != "#":
                continue
            # print(char1, ci1, char2, ci2)
            dx = ci2 - ci1
            if ri + dx < len(rows):
                lower_row = rows[ri + dx]
                if lower_row[ci1] == "#" and lower_row[ci2] == "#":
                    nsquares += 1

solution = nsquares
print(solution)
print(f"{(time() - st):.4f}s")
