import Foundation

func problem1(_ grid: [[Character]]) -> Int {
    let h = grid.count
    let w = grid[0].count
    var numSquares = 0;

    for row in  0..<h {
        for col in 0..<w {
            if grid[row][col] != "#" {
                continue
            }

            for side in 1..<min(h - row, w - col) {
                if grid[row][col + side] == "#" &&
                    grid[row + side][col] == "#" &&
                    grid[row + side][col + side] == "#" {
                    numSquares += 1
                }
            }
        }
    }

    return numSquares
}

func main() {
    let args = CommandLine.arguments
    guard args.count > 1 else {
        fputs("Usage: \(args[0]) <input-file>\n", stderr)
        exit(1)
    }

    let grid = readGrid(args[1])
    print(grid)

    print(problem1(grid))
}

main()