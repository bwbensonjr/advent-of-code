import sys

def main():
    file_name = sys.argv[1]
    search_word = sys.argv[2]
    matrix = read_file(file_name)
    word_list = []
    word_list.extend(matrix)
    word_list.extend(transpose(matrix))
    word_list.extend(diagonals_pos(matrix))
    word_list.extend(diagonals_neg(matrix))
    rev_word_list = [word[::-1] for word in word_list]
    word_list.extend(rev_word_list)
    num_occurrences = sum([word.count(search_word) for word in word_list])
    print(num_occurrences)

def read_file(file_name):
    with open(file_name) as in_file:
        matrix = in_file.read().split()
    return matrix

def transpose(matrix):
    new_rows = []
    width = len(matrix[0])
    for x in range(width):
        new_row = "".join(ch[x] for ch in matrix)
        new_rows.append(new_row)
    return new_rows
        
def diagonals_pos(matrix):
    n = len(matrix)
    m = len(matrix[0])
    res = []
    for d in range(n+m-1):
        line = []
        for y in range(max(0, d-m+1), min(n, d+1)):
            x = d - y
            line.append(matrix[y][x])
        res.append("".join(line))
    return res

def diagonals_neg(matrix):    
    n = len(matrix)
    m = len(matrix[0])
    res = []
    for d in range(n+m-1):
        line = []
        for y in range(max(0, d-m+1), min(n, d+1)):
            x = y + (m-d-1)
            line.append(matrix[y][x])
        res.append("".join(line))
    return res

if __name__ == "__main__":
    main()
    
