import sys
from time import time

input_filename = sys.argv[1]

# data structure to load input into

program = None

with open(input_filename) as f:
    for line in f.readlines():
        # load line into data structure
        program = line

st = time()

pattern = "roygbv"

# colordistMap[currcolor][nextcolor] = dist between them
colorDistMap = {c: {} for c in pattern}

for currColorIdx in range(6):
    currColor = pattern[currColorIdx]
    nextColorIdx = currColorIdx + 1
    nextColorDist = 1
    for i in range(6):
        nextColorIdx = 0 if nextColorIdx > 5 else nextColorIdx
        nextColor = pattern[nextColorIdx]
        colorDistMap[currColor][nextColor] = nextColorDist
        nextColorIdx += 1
        nextColorDist += 1

# Compute color counts from program
cts = {c: 0 for c in pattern}
for c in program:
    cts[c] += 1

# optimal order if all colors are in pattern
bestOrder = "rvbgyo"

dist = 0
lastColor = "r"
for c in bestOrder:
    numOfC = cts[c]
    if numOfC > 0:
        # 1 transitional step
        dist += colorDistMap[lastColor][c]
        # n-1 steps of size 6
        dist += (numOfC - 1) * 6
        lastColor = c


solution = dist

print(solution)
print(f"{(time() - st):.4f}s")
