import Foundation

typealias Graph = [String:Location]

enum Location {
    case at(Int, Int)
    case from(Int, Int, String)
    case between(String, String)
}

func parseLine (_ line: String) -> (String, Location) {
    let split = line.components(separatedBy: " ")
    if line.contains("at") {
        let coords = split[3].components(separatedBy: ",")
        return (split[0], .at(Int(coords[0])!, Int(coords[1])!))
    }
    if line.contains("from") {
        let coords = split[2].components(separatedBy: ",")
        return (split[0], .from(Int(coords[0])!, Int(coords[1])!, split[4]))
    }
    if line.contains("between") {
        return (split[0], .between(split[3], split[5]))
    }

    print("Could not parse: \(line)")
    exit(1)
}

func buildGraph(_ lines: [String]) -> Graph {
    // uniquingKeysWith is dropping duplicate keys. Works only for Problem 1
    return Dictionary(lines.map { parseLine($0) }, uniquingKeysWith: { first, _ in first })
}

func findLocation(_ node: String, _ graph: Graph) -> (Int, Int) {
    let location = graph[node]!
    switch location {
    case .at(let x, let y):
        return (x, y)
    case .from(let x, let y, let target):
        let targetCoord = findLocation(target, graph)
        return (targetCoord.0 + x, targetCoord.1 + y)
    case .between(let a, let b):
        let coordA = findLocation(a, graph)
        let coordB = findLocation(b, graph)
        return ((coordA.0 + coordB.0) / 2, (coordA.1 + coordB.1) / 2)
    }
}

func problem1(_ graph: Graph) -> (Int, Int) {
    return findLocation("SHOVEL", graph)
}

func main() {
    let args = CommandLine.arguments
    guard args.count > 1 else {
        fputs("Usage: \(args[0]) <input-file>\n", stderr)
        exit(1)
    }

    let graph = buildGraph(readLines(args[1]))
    let result1 = problem1(graph)
    print("\(result1.0),\(result1.1)")
}

main()