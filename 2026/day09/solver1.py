from itertools import combinations
import sys
from time import time

input_filename = sys.argv[1]

# data structure to load input into
board = []

with open(input_filename) as f:
    for line in f.readlines():
        # load line into data structure
        board.append(list(line.strip()))

st = time()


dirToDiff = {"u": (-1, 0), "d": (1, 0), "l": (0, -1), "r": (0, 1)}

dirPairToTrace = {}
traceToDirPair = {}
for dirPair in combinations("udlr", 2):
    pickedTrace = None
    match dirPair:
        case ("u", "d"):
            pickedTrace = "|"
        case ("u", "l"):
            pickedTrace = "J"
        case ("u", "r"):
            pickedTrace = "L"
        case ("d", "l"):
            pickedTrace = "7"
        case ("d", "r"):
            pickedTrace = "F"
        case ("l", "r"):
            pickedTrace = "-"
    dirPairToTrace[dirPair] = pickedTrace
    dirA, dirB = dirPair
    dirPairToTrace[(dirB, dirA)] = pickedTrace
    traceToDirPair[pickedTrace] = dirPair
# print(dirPairToTrace)

opp_map = {"d": "u", "u": "d", "l": "r", "r": "l"}


def pboard():
    for l in board:
        print("".join(l))


def edgeBoard(board):
    new_board = []
    nbw = len(board[0]) + 2
    new_board.append(["#" for _ in range(nbw)])
    for r in board:
        nr = ["#"] + r + ["#"]
        new_board.append(nr)
    new_board.append(["#" for _ in range(nbw)])
    return new_board


def deEdgeBoard(board: list[list]):
    new_board = []
    for r in board[1:-1]:
        nr = r.copy()
        nr = nr[1:-1]
        new_board.append(nr)
    return new_board


def get_neighbors(row: int, col: int):
    for dir, diff in dirToDiff.items():
        dr, dc = diff
        nr, nc = (row + dr, col + dc)
        if (nr >= 0) and (nr < len(board)) and (nc >= 0) and (nc < len(board[0])):
            nval = board[nr][nc]
            tracing_in = False
            if nval not in "#.":
                nbrDirs = traceToDirPair[nval]
                my_rel_dir = opp_map[dir]
                tracing_in = my_rel_dir in nbrDirs
            yield dir, nr, nc, nval, tracing_in


# pboard()

traceChars = "-|FJ7L"


def remove_impossibles(nbr: tuple, currPossibles: set):
    ndir, nr, nc, nval, tracing_in = nbr
    if nval == ".":  # we gain no info afaik
        return
    # either a block or they're not tracing into me, so we can't be anything that traces ndir
    cannot_trace_to = nval == "#" or not tracing_in
    currPossibles.difference_update(
        t for t in traceChars if ((ndir in traceToDirPair[t]) == cannot_trace_to)
    )


# pboard()
board = edgeBoard(board)
# pboard()
changed_in_pass = True
ct = 0
while changed_in_pass:
    changed_in_pass = False
    for r, row in enumerate(board):
        for c, val in enumerate(row):
            if val == ".":  # we may be able to be filled
                nbrs = list(get_neighbors(r, c))
                possible = set(traceChars)
                for nbr in nbrs:
                    remove_impossibles(nbr, possible)
                if len(possible) == 1:
                    only = next(iter(possible))
                    board[r][c] = only
                    changed_in_pass = True
    ct += 1


# pboard()
board = deEdgeBoard(board)
# pboard()

trace_to_base = {"|": 2, "-": 3, "F": 5, "7": 7, "L": 11, "J": 13}


def getPrintTime(board: list[list]):
    amt = 0
    rposfactor = 0
    for r in board:
        cPosFactor = 0
        for char in r:
            if char not in ".#":
                fac = 1 + rposfactor + cPosFactor
                base = trace_to_base[char]
                amt += fac * base
            cPosFactor += 1000
        rposfactor += 1
    return amt


solution = getPrintTime(board)
print(solution)
print(f"{(time() - st):.4f}s")
