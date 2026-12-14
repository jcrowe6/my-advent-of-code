from collections import deque
from itertools import permutations
import sys
from time import time

input_filename = sys.argv[1]

# data structure to load input into
raw_mazes = []
curr_maze = []
with open(input_filename) as f:
    for line in f.readlines():
        # load line into data structure
        if line == "\n":
            raw_mazes.append(curr_maze)
            curr_maze = []
        else:
            curr_maze.append(list(line.strip()))
raw_mazes.append(curr_maze)
maze_splits = []
for raw_maze in raw_mazes:
    vert_cs = []
    for c in range(len(raw_maze[0])):
        allWall = True
        for row in raw_maze:
            if row[c] != "#":
                allWall = False
        if allWall:
            vert_cs.append(c)
    # print(vert_cs)
    maze_splits.append(vert_cs)

# print(raw_mazes)
split_mazes = []
for raw_maze, splits in zip(raw_mazes, maze_splits):
    submazes = []
    for c1, c2 in zip(splits[:-1], splits[1:]):
        submaze = []
        for r in range(len(raw_maze)):
            submaze.append(raw_maze[r][c1 : c2 + 1])
        submazes.append(submaze)
    split_mazes.append(submazes)

# for submazes in split_mazes:
#     for sm in submazes:
#         for r in sm:
#             print("".join(r))
#     print("")


def unvisited_nbrs(sm, curr, visited):
    nbrs = []
    for dr, dc in [(1, 0), (0, 1), (-1, 0), (0, -1)]:
        cr, cc, steps = curr
        nr, nc = cr + dr, cc + dc
        if sm[nr][nc] != "#" and (nr, nc) not in visited:
            nbrs.append((nr, nc, steps + 1))
    return nbrs


def bfs(sm):
    q = deque()
    visited = set()
    start = (1, 1, 0)
    targetPos = (len(sm) - 2, len(sm[0]) - 2)
    tr, tc = targetPos
    assert sm[tr][tc] == "S"
    visited.add(start)
    q.append(start)
    while q:
        curr = q.pop()
        for nbr in unvisited_nbrs(sm, curr, visited):
            nr, nc, steps = nbr
            npos = (nr, nc)
            if npos == targetPos:
                return steps
            visited.add(npos)
            q.append(nbr)


st = time()

# solve
totals = []
for sms in split_mazes:
    least = 0
    for sm in sms:
        least += bfs(sm)
    totals.append(least)

solution = 1
for t in totals:
    solution *= t
print(solution)
print(f"{(time() - st):.4f}s")
