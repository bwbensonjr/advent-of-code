import sys

def main():
    map_str = file_to_string(sys.argv[1])
    # map_str = file_to_string("data-practice.txt")
    map = Map(map_str)
    while True:
        # print(map)
        result = map.step()
        print(result)
        if result == "done":
            print(map)
            print(map.num_visited())
            return

class Map:
    OBSTACLE = "#"
    VISITED = "X"
    DIRS = ["^", ">", "v", "<"]
    STEP = {
        "<": (-1, 0),
        ">": (1, 0),
        "^": (0, -1),
        "v": (0, 1),
    }
    TURN = {
        "^": ">",
        ">": "v",
        "v": "<",
        "<": "^",
    }
    def __init__(self, map_str):
        lines = map_str.split("\n")[:-1]
        self.map_array = [[ch for ch in line] for line in lines]
        self.height = len(self.map_array)
        self.width = len(self.map_array[0])
        self.x, self.y, self.direction = self.find_position()

    def find_position(self):
        """Find starting point and direction."""
        for y in range(self.height):
            for x in range(self.width):
                ch = self.map_array[y][x]
                if ch in Map.DIRS:
                    return (x, y, ch)

    def step(self):
        step_x, step_y = Map.STEP[self.direction]
        next_x = self.x + step_x
        next_y = self.y + step_y
        if ((next_x < 0) or
            (next_x >= self.width) or
            (next_y < 0) or
            (next_y >= self.height)):
            # If we've gone off the map, we are done
            self.map_array[self.y][self.x] = Map.VISITED
            return "done"
        next_ch = self.map_array[next_y][next_x]
        if next_ch == Map.OBSTACLE:
            self.direction = Map.TURN[self.direction]
            return self.direction
        else:
            self.map_array[self.y][self.x] = Map.VISITED
            self.x = next_x
            self.y = next_y
            self.map_array[self.y][self.x] = self.direction
            return (next_x, next_y)

    def num_visited(self):
        num_v = 0
        for y in range(self.height):
            for x in range(self.width):
                if self.map_array[y][x] == Map.VISITED:
                    num_v = num_v + 1
        return num_v

    def __repr__(self):
        repr_str = "\n".join("".join(ch for ch in line) for line in self.map_array)
        return repr_str
    
def file_to_string(file_name):
    with open(file_name) as in_file:
        file_str = in_file.read()
    return file_str
    
if __name__ == "__main__":
    main()

