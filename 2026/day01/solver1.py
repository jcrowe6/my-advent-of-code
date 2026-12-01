import sys
from time import time

input_filename = sys.argv[1]

# data structure to load input into
ids = []

with open(input_filename) as f:
    for line in f.readlines():
        # load line into data structure
        ids.append(int(line))
        pass

st = time()

cts = {}
for id in ids:
    cts[id] = 1 if id not in cts else cts[id] + 1

cts = list(cts.items())
cts.sort(key=lambda x: x[1])
top3 = [t[0] for t in cts[-3:]]

solution = top3[0] * top3[1] * top3[2]

print(solution)
print(f"{(time() - st):.4f}s")
