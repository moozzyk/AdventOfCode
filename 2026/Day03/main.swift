import Foundation

func getNumSquares(_ grid: [[Character]], _ row: Int, _ col: Int, _ side: Int, _ maxOffset: Int) -> Int {
    var numSquares = 0
    for s in 0..<maxOffset{
        if grid[row][col + s] == "#" &&
            grid[row + s][col + side] == "#" &&
            grid[row + side][col + side - s] == "#" &&
            grid[row + side - s][col] == "#" {
                numSquares += 1
        }
    }
    return numSquares;
}

func solve(_ grid: [[Character]], allowRotation: Bool) -> Int {
    let h = grid.count
    let w = grid[0].count
    var numSquares = 0;

    for row in  0..<h {
        for col in 0..<w {
            for side in 1..<min(h - row, w - col) {
                numSquares += getNumSquares(grid, row, col, side, allowRotation ? side : 1)
            }
        }
    }

    return numSquares
}

func problem1(_ grid: [[Character]]) -> Int {
    return solve(grid, allowRotation: false)
}

func problem2(_ grid: [[Character]]) -> Int {
    return solve(grid, allowRotation: true)
}

func main() {
    let args = CommandLine.arguments
    guard args.count > 1 else {
        fputs("Usage: \(args[0]) <input-file>\n", stderr)
        exit(1)
    }

    let grid = readGrid(args[1])
    print(problem1(grid))
    print(problem2(grid))
}

main()