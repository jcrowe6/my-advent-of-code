# Given all the polyomino placements for the same board, generates the
# Incidence matrix representation for solving the exact cover problem
# https://en.wikipedia.org/wiki/Exact_cover#Incidence_matrix
# That is, for example with a board of 43 cells, 9 polyominos, with 800 possible placements total
# Returns an 800 x 43 matrix (800 x 52 if encoding the "at most 1" constraint)
# Each row represents the placement of 1 polyomino, with 1's set in columns that affects
# The first 41 columns represent a specific cell being occupied, the last 9 represent a specific polyomino being used
# also returns:
# idx_to_placement: converts specific row index to it's corresponding original Placement object
# date_to_col: converts a month or day to it's corresponding column index
# poly_is: converts a polyomino of one type to all the indices that are placements of that polyomino (incl. transformations)
# col_idx_to_absolute:
import numpy as np


def make_incidence_matrix(all_polyomino_placements, encode_atmost1_constraint=False):
    polys = list(all_polyomino_placements.keys())
    board = all_polyomino_placements[polys[0]][0].board
    cell_to_col = {}
    date_to_col = {"month": {}, "day": {}}
    col_idx_to_absolute = {}
    j = 0
    for y in range(board.max_y_idx + 1):
        for x in range(board.max_x_idx + 1):
            if board.board[y][x] != "X":
                cell_to_col[(x, y)] = j
                col_idx_to_absolute[j] = (x, y)
                if y < 2:
                    date_to_col["month"][(y * 6) + x + 1] = j
                elif y < 6:
                    date_to_col["day"][((y - 2) * 7) + x + 1] = j
                else:
                    date_to_col["day"][((y - 2) * 7) + x - 1] = j
                j += 1
    n_cells = len(cell_to_col)  # always 43 for our board
    n_polys = len(polys)  # always 9 for our polyominos
    n_placements = sum(
        len(pms) for pms in all_polyomino_placements.values()
    )  # varies based on the day's board

    inc_mtx = np.zeros(
        (n_placements, n_cells + (n_polys if encode_atmost1_constraint else 0))
    )
    idx_to_placement = {}

    i = 0  # row / placement index
    poly_j = n_cells  # col / "use poly exactly once" constraint index
    poly_is = {}
    for poly in polys:
        placements = all_polyomino_placements[poly]
        for placement in placements:
            idx_to_placement[i] = placement
            if poly not in poly_is:
                poly_is[poly] = []
            poly_is[poly].append(i)
            for cell in placement.absolute_cells:
                j = cell_to_col[cell]
                inc_mtx[i, j] = 1  # set each cell occupied
            if encode_atmost1_constraint:
                inc_mtx[i, poly_j] = 1  # set the polyomino's used
            i += 1
        poly_j += 1
    return inc_mtx  # , idx_to_placement, date_to_col, poly_is, col_idx_to_absolute
