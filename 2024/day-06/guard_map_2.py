import sys

def main():
    map_str = file_to_string(sys.argv[1])
    # map_str = file_to_string("data-practice.txt")
    map = Map(map_str)
    num_loops = 0
    for y in range(map.height):
        for x in range(map.width):
            if map.map_array[y][x] == Map.OPEN:
                map.initialize_map()
                map.map_array[y][x] = Map.OBSTACLE
                if has_loop(map):
                    print(map.x, map.y, map.direction)
                    num_loops = num_loops + 1
                map.map_array[y][x] = Map.OPEN
    print(num_loops)
            
def has_loop(map):
    while True:
        result = map.step()
        if result == "done":
            return False
        if result == "loop":
            return True
        
class Map:
    OBSTACLE = "#"
    VISITED = "X"
    OPEN = "."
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
        self.initial_position = self.find_position()

    def find_position(self):
        """Find starting point and direction."""
        for y in range(self.height):
            for x in range(self.width):
                ch = self.map_array[y][x]
                if ch in Map.DIRS:
                    return (x, y, ch)

    def initialize_map(self):
        self.visited = {}
        x, y, direction = self.initial_position
        self.record_position(x, y, direction)

    def record_position(self, x, y, direction):
        if (x, y, direction) in self.visited:
            return "loop_detected"
        else:
            self.visited[(x, y, direction)] = True
        self.x = x
        self.y = y
        self.direction = direction

    def step(self):
        """Move to next position and record."""
        step_x, step_y = Map.STEP[self.direction]
        next_x = self.x + step_x
        next_y = self.y + step_y
        # If we've gone off the map, we are done
        if ((next_x < 0) or
            (next_x >= self.width) or
            (next_y < 0) or
            (next_y >= self.height)):
            return "done"
        # Check to see if we would hit an obstacle
        next_ch = self.map_array[next_y][next_x]
        if next_ch == Map.OBSTACLE:
            # Only change direction, don't move
            new_direction = Map.TURN[self.direction]
            loop_detected = self.record_position(self.x, self.y, new_direction)
            if loop_detected:
                return "loop"
            else:
                return "turn"
        else:
            # Otherwise, move to new position
            loop_detected = self.record_position(next_x, next_y, self.direction)
            if loop_detected:
                return "loop"
            else:
                return "forward"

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

