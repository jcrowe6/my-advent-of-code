import math
import sys
from time import time

input_filename = sys.argv[1]

# data structure to load input into
adj_map = {}

with open(input_filename) as f:
    for line in f.readlines():
        id1, rest = line.strip().split("-")
        id1 = int(id1)
        if id1 not in adj_map:
            adj_map[id1] = set()
        restids = map(int, rest.split(","))
        for id2 in restids:
            if id2 not in adj_map:
                adj_map[id2] = set()
            adj_map[id1].add(id2)
            adj_map[id2].add(id1)


st = time()

# print(adj_map)

# idea, "unfold" onto grid, starting from anywhere....
# problem: how do we know what direction to place the neighbors
# 3 cases: central edge and corner
# central: 4 neighbors
# edge: 3 neighbors
# corner: 2 neighbors
# aha
# find a corner and unfold from there.
# wlog we can say it's the upper left one, and pick either of its neighbors to be right and the other down.
# then unfold the rest

# size of square grid
grid_len = int(math.sqrt(len(adj_map)))

grid = []
for _ in range(grid_len):
    grid.append([-1 for _ in range(grid_len)])

# track what's been placed
ongrid = set()


# prettyprint
def pgrid():
    for r in grid:
        print(r)


somecorner_id = next(filter(lambda x: len(x[1]) == 2, adj_map.items()))[0]
# print(somecorner)

# what about a simple back and forth fill alg
# we can start from any corner, and know that we can place a line of edges to another corner
# when that's hit, that corner knows where to place its other (lower) neighbor
# that edge then has 2 unplaced neighbors: an edge and a central.
# we can take the central, and since the top row is placed might be able to fill out the rest of the second line
# any given central in this row knows its previous nbr and can look up on the grid to find one of its other nbrs
# it needs to decide which of its other 2 nbrs to place next
# it decides by looking ahead and up
# the next light to place is whichever of its neighbors has that light as a neighbor.

last_id = None
last_r = None
last_c = None


def place(row, col, val):
    grid[row][col] = val
    ongrid.add(val)


def kind(val):
    nnbrs = len(adj_map[val])
    if nnbrs == 2:
        return "corner"
    if nnbrs == 3:
        return "edge"
    if nnbrs == 4:
        return "central"
    return "WHAT"


def get_unplaced_nbr_with_kind(val, wantedkind: str | list[str]):
    if isinstance(wantedkind, str):
        wantedkind = [wantedkind]
    return next(
        filter(lambda x: x not in ongrid and kind(x) in wantedkind, iter(adj_map[val]))
    )


def get_unplaced_nbr_having_nbr_with_id(val, needing_id: int):
    return next(
        filter(
            lambda x: x not in ongrid and needing_id in adj_map[x], iter(adj_map[val])
        )
    )


# place the corner
place(0, 0, somecorner_id)

# each light that's just been placed places the next one of its neighbors in a back and forth fashion
for r in range(grid_len):
    go_right = r % 2 == 0
    start, end, by = (0, grid_len, 1) if go_right else (grid_len - 1, -1, -1)
    for c in range(start, end, by):
        if r == grid_len - 1 and c == grid_len - 1:  # nothing to do on very last cell
            continue
        nextr, nextc, dropping = (
            (r, c + by, False) if c + by not in (-1, grid_len) else (r + 1, c, True)
        )
        # print(r, c, "-", nextr, nextc)
        # pgrid()
        justplaced_id = grid[r][c]
        # print(justplaced_id)
        assert justplaced_id != -1
        assert justplaced_id in ongrid
        # place one of the init corners nbrs, both are edges
        if r == 0 and c == 0:
            someedge = next(iter(adj_map[justplaced_id]))
            place(nextr, nextc, someedge)
        # top row, no lookahead, just place whichever of your unplaced nbrs is an edge or a corner
        # also whenever "dropping" / going down a row, can just grab unplaced edge/corner nbr
        elif r == 0 or dropping:
            valid_nbr = get_unplaced_nbr_with_kind(justplaced_id, ["edge", "corner"])
            place(nextr, nextc, valid_nbr)
        # now can just lookahead to pick among nbrs
        else:
            next_and_up_id = grid[r - 1][nextc]
            valid_nbr = get_unplaced_nbr_having_nbr_with_id(
                justplaced_id, next_and_up_id
            )
            place(nextr, nextc, valid_nbr)

# print("done")
# pgrid()

mid = (grid_len - 1) // 2

solution = grid[mid][mid]
print(solution)
print(f"{(time() - st):.4f}s")
