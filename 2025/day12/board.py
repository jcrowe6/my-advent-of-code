from copy import deepcopy
from polyomino import Polyomino
from typing import List, Dict


class PolyominoBoardPlacement:
    def __init__(self, polyomino, board, x, y):
        if not board.can_place(x, y, polyomino):
            raise ValueError
        self.polyomino = polyomino
        self.board = board
        self.x = x
        self.y = y
        self.absolute_cells = set()
        for px, py in polyomino.cells:
            self.absolute_cells.add((x + px, y + py))
        self.index = (
            None  # used later for indexing this placement in the incidence matrix
        )

    def __str__(self):
        boardcopy = deepcopy(self.board.board)
        for x, y in self.absolute_cells:
            boardcopy[y][x] = "O"
        out = ""
        for row in boardcopy:
            out += " ".join(row) + "\n"
        return out

    def __repr__(self):
        return self.__str__()


class Board:
    def __init__(self, shape: tuple[int]):
        cols, rows = shape
        self.board = []
        for r in range(rows):
            self.board.append([" "] * cols)
        self.max_x_idx = cols - 1
        self.max_y_idx = rows - 1

    # Checks if a polyomino in a given orientation can be placed with it's (0,0) cell on
    # x,y on the board
    def can_place(self, x, y, polyomino):
        for px, py in polyomino.cells:
            ppx = x + px
            ppy = y + py
            if ppx > self.max_x_idx or ppy > self.max_y_idx:
                return False
            if self.board[ppy][ppx] == "X":
                return False
        return True

    def get_all_valid_placements(
        self, polys: List[Polyomino]
    ) -> Dict[Polyomino, List[PolyominoBoardPlacement]]:
        out = {}
        for p in polys:
            for pt in p.get_all_unique_transformations():
                placements = []
                for x in range(self.max_x_idx + 1):
                    for y in range(self.max_y_idx + 1):
                        if self.can_place(x, y, pt):
                            placements.append(PolyominoBoardPlacement(pt, self, x, y))
                if p in out:
                    out[p] += placements
                else:
                    out[p] = placements
        return out

    def __str__(self):
        out = ""
        for row in self.board:
            out += " ".join(row) + "\n"
        return out

    def __repr__(self):
        return self.__str__()
