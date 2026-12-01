import Foundation

func readInput(_ path: String) -> [String] {
    guard let contents = try? String(contentsOfFile: path, encoding: .utf8) else {
        fputs("Could not read file: \(path)\n", stderr)
        exit(1)
    }
    return contents.split(separator: "\n", omittingEmptySubsequences: false).map(String.init)
}

func problem1(_ numbers: [Int]) -> Int {
    var freq = [Int: Int]()
    for n in numbers {
        freq[n, default: 0] += 1
    }
    return freq.sorted {$0.value > $1.value}.prefix(3).map(\.key).reduce(1, *)
}

func main() {
    let args = CommandLine.arguments
    guard args.count > 1 else {
        fputs("Usage: \(args[0]) <input-file>\n", stderr)
        exit(1)
    }

    let lines = readInput(args[1]).map{ Int($0)!}
    print(problem1(lines))
}

main()