import sys
from time import time
from polyomino import Polyomino
from board import Board, PolyominoBoardPlacement
from coversolver import make_incidence_matrix
from copy import deepcopy

input_filename = sys.argv[1]

shapes = {}
curr_idx = None
trees = []
with open(input_filename) as f:
    for line in f.readlines():
        line = line.strip()
        if line == "":
            continue
        elif line[-1] == ":":  # index
            curr_idx = int(line[:-1])
            shapes[curr_idx] = []
        elif line[0] in [".", "#"]:
            shapes[curr_idx].append(list(line.strip()))
        else:
            shape, amounts = line.split(":")
            shape = tuple(map(int, shape.split("x")))
            amounts = list(map(int, amounts.split()))
            trees.append((shape, amounts))

# I've done this (polyomino tile covering) before! using Z3
# for the whole year puzzle, going to reuse that code
# see more here https://jcrowell.net/posts/whole-year-sat

st = time()

idx_to_poly = {}
for idx in shapes:
    shape = shapes[idx]
    p = Polyomino(tree_map_list=shape)
    idx_to_poly[idx] = p

for shape, amounts in trees:
    board = Board(shape)

    # the polys we're allowed to use this problem
    polys = []
    for i, amt in enumerate(amounts):
        for _ in range(amt):
            poly = deepcopy(idx_to_poly[i])
            polys.append(poly)

    all_valid_placements = board.get_all_valid_placements(polys)

    inc_matrix = make_incidence_matrix(
        all_valid_placements, encode_atmost1_constraint=True
    )

    print(inc_matrix)


solution = 1
print(solution)
print(f"{(time() - st):.4f}s")
