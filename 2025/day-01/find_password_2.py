import sys

NUM_DIAL_DIGITS = 100

def main():
    input_file = sys.argv[1]
    with open(input_file) as f:
        input_lines = f.read().split("\n")[:-1]
    dial_value = 50
    dial_zero_count = 0
    for line in input_lines:
        direction = line[0]
        magnitude = int(line[1:])
        if direction == "L":
            amount = -magnitude
        elif direction == "R":
            amount = magnitude
        else:
            print(f"Rotation direction must be 'L' or 'R': {line}")
            sys.exit(1)
        total = dial_value + amount
        new_dial_value = total % NUM_DIAL_DIGITS
        times_past_zero = abs(total // NUM_DIAL_DIGITS)
        print(f"{line=} {direction=} {amount=} {times_past_zero=}, {new_dial_value=}")
        dial_zero_count += times_past_zero
        dial_value = new_dial_value
    print(f"Dial zero count: {dial_zero_count}")

if __name__ == "__main__":
    main()
    
