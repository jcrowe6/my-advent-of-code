import sys
from time import time

input_filename = sys.argv[1]


# data structure to load input into
class Location:
    def __init__(self, name: str):
        self.name = name

    def __str__(self):
        x, y = self.coords()
        return f"{type(self).__name__} {self.name} - {x},{y}"

    def coords(self) -> tuple[int, int]:
        raise NotImplementedError()


class AtLoc(Location):
    def __init__(self, name, x, y):
        super().__init__(name)
        self.x = x
        self.y = y

    def coords(self):
        return self.x, self.y


class FromLoc(Location):
    def __init__(self, name: str, otherLoc: Location, dx: int, dy: int):
        super().__init__(name)
        self.otherLoc = otherLoc
        self.dx = dx
        self.dy = dy

    def coords(self):
        otherX, otherY = self.otherLoc.coords()
        return otherX + self.dx, otherY + self.dy


class BetwLoc(Location):
    def __init__(self, name: str, locA: Location, locB: Location):
        super().__init__(name)
        self.locA = locA
        self.locB = locB

    def coords(self):
        locAX, locAY = self.locA.coords()
        locBX, locBY = self.locB.coords()
        return (locAX + locBX) // 2, (locAY + locBY) // 2


def parse_line(instr: str) -> tuple:
    words = instr.split(" ")
    name = words[0]
    if "at" in instr:
        x, y = tuple(map(int, words[3].split(",")))
        return name, "at", x, y
    if "from" in instr:
        otherName = words[4]
        dx, dy = tuple(map(int, words[2].split(",")))
        return name, "from", dx, dy, otherName
    if "between" in instr:
        otherNameA = words[3]
        otherNameB = words[5]
        return name, "between", otherNameA, otherNameB


# just makes DAG of loc names
# dep_graph: dict[str, set[str]] = {}

name_to_parts: dict[str, tuple] = {}
name_to_loc: dict[str, Location] = {}

with open(input_filename) as f:
    for line in f.readlines():
        line = line.strip()
        name, *parts = parse_line(line)
        name_to_parts[name] = parts

st = time()


def init_by_name(locName: str) -> Location:
    if locName in name_to_loc:
        return name_to_loc[locName]
    kind, *rest = name_to_parts[locName]
    if kind == "at":
        x, y = rest
        loc = AtLoc(locName, x, y)
        name_to_loc[locName] = loc
        return loc
    if kind == "from":
        dx, dy, otherName = rest
        otherLoc = init_by_name(otherName)
        loc = FromLoc(locName, otherLoc, dx, dy)
        name_to_loc[locName] = loc
        return loc
    if kind == "between":
        otherNameA, otherNameB = rest
        otherLocA = init_by_name(otherNameA)
        otherLocB = init_by_name(otherNameB)
        loc = BetwLoc(locName, otherLocA, otherLocB)
        name_to_loc[locName] = loc
        return loc


shovel = init_by_name("SHOVEL")
solution = ",".join(map(str, shovel.coords()))


print(solution)
print(f"{(time() - st):.4f}s")
