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

func createGrid(_ graph: Graph, _ topLeftNode: Int) -> [[Int]] {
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
                grid[row][col] = candidates.first!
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
    let grid = createGrid(graph, topLeftNode)
    return grid[grid.count / 2][grid.count / 2]
}

func main() {
    let args = CommandLine.arguments
    guard args.count > 1 else {
        fputs("Usage: \(args[0]) <input-file>\n", stderr)
        exit(1)
    }
    let graph = buildGraph(readLines(args[1]))
    print(problem1(graph))
}

main()