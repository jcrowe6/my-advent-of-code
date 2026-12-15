from collections import deque
import heapq
from itertools import permutations
from math import sqrt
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


def unvisited_nbrs(
    sms: list[list[list[str]]],
    currState: tuple[int],
    visitedPoss: set[tuple[int]],
    targetPoss: tuple[int],
):
    nbrs = []
    for dr, dc in [(0, 1), (1, 0), (-1, 0), (0, -1)]:
        poss = currState[:-1]
        steps = currState[-1]
        new_poss = []
        for i in range(1, len(poss) - 1, 2):
            cr = poss[i]
            cc = poss[i + 1]
            nr, nc = cr + dr, cc + dc
            n_sm = i // 2
            if sms[n_sm][nr][nc] != "#":
                new_poss.append(nr)
                new_poss.append(nc)
            else:
                new_poss.append(cr)
                new_poss.append(cc)
        new_poss = tuple(new_poss)
        if new_poss not in visitedPoss:
            nbrs.append(
                (steps + 1 + h(new_poss, targetPoss),) + new_poss + (steps + 1,),
            )
    return nbrs


def h(curPoss: tuple, targetPoss: tuple):
    cost = 0
    tr, tc = targetPoss[0], targetPoss[1]

    for i in range(0, len(curPoss), 2):
        cr, cc = curPoss[i], curPoss[i + 1]
        costi = abs(tr - cr) + abs(tc - cc)
        cost += costi
    # print(curPoss, targetPoss)
    # print(cost)
    # input()
    return sqrt(cost)


# same just state is concat of all coords plus nsteps


def bfs(sms):
    gi = 0
    qStates = []
    visitedPoss = set()
    n_sms = len(sms)
    startpos = [1] * (2 * n_sms)
    targetPos = tuple([len(sms[0]) - 2] * (2 * n_sms))
    startState = tuple([0 + h(startpos, targetPos)] + startpos + [0])

    # print(targetPos)
    visitedPoss.add(startState[1:-1])
    heapq.heappush(qStates, startState)
    while qStates:
        gi += 1
        currState = heapq.heappop(qStates)
        # if gi % 100000 == 0:
        #     print(currState)
        # input()
        for nbr in unvisited_nbrs(sms, currState, visitedPoss, targetPos):
            poss = nbr[1:-1]
            steps = nbr[-1]
            if poss == targetPos:
                return steps
            visitedPoss.add(poss)
            heapq.heappush(qStates, nbr)


st = time()

totals = []
# rnd = 1
for sms in split_mazes:
    # print("Maze set", rnd)
    least = bfs(sms)
    # print(least)
    totals.append(least)
    # rnd += 1

# print(bfs(split_mazes[0]))

solution = 1
for t in totals:
    solution *= t
print(solution)
print(f"{(time() - st):.4f}s")
