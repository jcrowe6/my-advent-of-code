# Tile cover puzzle solver
# Ported from my work on https://jcrowell.net/posts/whole-year-sat


class Polyomino:
    # Stores polyominoes as a set of cells (x,y) tuples
    def __init__(self, cells=None, tree_map_list=None):
        if cells:
            self.cells = cells
            self.max_x = 0
            self.max_y = 0
            for x, y in self.cells:
                self.max_x = max(self.max_x, x)
                self.max_y = max(self.max_y, y)
        elif tree_map_list is not None:
            self.init_str = None
            self.cells = set()
            self.max_x = 0
            self.max_y = 0
            y = 0
            for row in tree_map_list:
                x = 0
                for c in row:
                    if c == "#":
                        self.cells.add((x, y))
                        self.max_x = max(self.max_x, x)
                        self.max_y = max(self.max_y, y)
                    x += 1
                y += 1
        else:
            raise ValueError

    def rotate90ccw(self):
        rotated = [(y, -x) for (x, y) in self.cells]

        min_x = min(x for x, y in rotated)
        min_y = min(y for x, y in rotated)

        shifted = [(x - min_x, y - min_y) for (x, y) in rotated]

        return Polyomino(cells=set(shifted))

    def reflect(self):
        reflected = [(x, -y) for (x, y) in self.cells]

        min_x = min(x for x, y in reflected)
        min_y = min(y for x, y in reflected)

        shifted = [(x - min_x, y - min_y) for (x, y) in reflected]

        return Polyomino(cells=set(shifted))

    def get_all_unique_transformations(self):
        seen = set()
        for reflect in [False, True]:
            p = self.reflect() if reflect else self
            for _ in range(4):
                key = frozenset(p.cells)
                if key not in seen:
                    seen.add(key)
                    yield p
                p = p.rotate90ccw()

    def __str__(self):
        outmtx = []
        for r in range(self.max_y + 1):
            outmtx.append([" "] * (self.max_x + 1))
        for x, y in self.cells:
            outmtx[y][x] = "#"
        outstr = ""
        for r in outmtx:
            outstr += "".join(r) + "\n"
        return "\n" + outstr

    def __repr__(self):
        return self.__str__()
