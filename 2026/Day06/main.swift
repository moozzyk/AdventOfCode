import Foundation

typealias Graph = [Int:Set<Int>]

func insertNode(_ graph:inout Graph, _ n1: Int, _ n2: Int) {
    graph[n1, default: Set<Int>()].insert(n2)
    graph[n2, default: Set<Int>()].insert(n1)

}

func buildGraph(_ lines: [String]) -> Graph {
    var graph = [Int:Set<Int>]()
    for l in lines {
        let t = l.components(separatedBy: "-")
        for n2 in t[1].components(separatedBy: ",") {
            insertNode(&graph, Int(t[0])!, Int(n2)!)
        }
    }
    return graph
}

func createGrid(_ graph: Graph, _ topLeftNode: Int, _ sortAsc: Bool) -> [[Int]] {
    let side = Int(Double(graph.count).squareRoot())
    var grid = Array(repeating: Array(repeating: 0, count: side), count: side)
    var processed = Set<Int>()
    for row in 0..<side {
        for col in 0..<side {
            if row > 0 && col > 0 {
                let commonNodes = graph[grid[row - 1][col]]!.intersection(graph[grid[row][col-1]]!)
                grid[row][col] = commonNodes.subtracting(processed).first!
            } else if row == 0 && col == 0 {
                grid[0][0] = topLeftNode
            } else if row == 0 {
                let candidates = graph[grid[row][col - 1]]!.subtracting(processed).filter { graph[$0]!.count <= 3 }
                grid[row][col] = sortAsc ? candidates.max()! : candidates.min()!
            } else if col == 0 {
                grid[row][col] = graph[grid[row - 1][col]]!.subtracting(processed).min()!
            }
            processed.insert(grid[row][col])
        }
    }
    return grid
}

func problem1(_ graph: Graph) -> Int {
    let topLeftNode = graph.filter { $0.1.count == 2 }.map {$0.0}.min()!
    let grid = createGrid(graph, topLeftNode, true)
    return grid[grid.count / 2][grid.count / 2]
}


func findCoordsFor2026(_ grid: [[Int]], _ coords: [Int:(Int, Int)]) -> (Int, Int)? {
    let rowOffset = 47 - coords[1]!.0
    let colOffset = 30 - coords[1]!.1
    let expectedCoords = [(47, 30), (29, 59), (56, 35)]

    for i in 1...3 {
        if coords[i]!.0 + rowOffset != expectedCoords[i - 1].0 ||
            coords[i]!.1 + colOffset != expectedCoords[i - 1].1 {
            return nil
        }
    }

    return (coords[2026]!.0 + rowOffset, coords[2026]!.1 + colOffset)
}

func problem2(_ graph: Graph) -> (Int, Int) {
    let pointsOfInterest = Set([1, 2, 3, 2026])
    let cornerNodes = graph.filter { $0.1.count == 2 }.map { $0.0 }
    for topLeftNode in cornerNodes {
        for sortAsc in [false, true] {
            let grid = createGrid(graph, topLeftNode, sortAsc)
            var coords = [Int:(Int, Int)]()
            for row in 0..<grid.count {
                for col in 0..<grid.count {
                    if pointsOfInterest.contains(grid[row][col]) {
                        coords[grid[row][col]] = (row, col)
                    }
                }
            }
            if let solution = findCoordsFor2026(grid, coords) {
                return solution
            }
        }
    }
    return (-1, -1)
}

func main() {
    let args = CommandLine.arguments
    guard args.count > 1 else {
        fputs("Usage: \(args[0]) <input-file>\n", stderr)
        exit(1)
    }
    let graph = buildGraph(readLines(args[1]))
    print(problem1(graph))
    let answer = problem2(graph)
    print("\(answer.0),\(answer.1)")
}

main()