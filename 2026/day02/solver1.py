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

# Compute total dist from program
currColor = "r"
totalDist = 0
for nextColor in program:
    dist = colorDistMap[currColor][nextColor]
    totalDist += dist
    currColor = nextColor

solution = totalDist

print(solution)
print(f"{(time() - st):.4f}s")
