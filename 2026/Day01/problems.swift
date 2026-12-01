import Foundation

func readInput(_ path: String) -> [String] {
    guard let contents = try? String(contentsOfFile: path, encoding: .utf8) else {
        fputs("Could not read file: \(path)\n", stderr)
        exit(1)
    }
    return contents.split(separator: "\n", omittingEmptySubsequences: false).map(String.init)
}

func problem(_ numbers: [Int], _ sortFunc: ((key: Int, value: Int), (key: Int, value: Int)) -> Bool) -> Int {
    var freq = [Int: Int]()
    for n in numbers {
        freq[n, default: 0] += 1
    }
    return freq.sorted(by: sortFunc).prefix(3).map(\.key).reduce(1, *)
}

func problem1(_ numbers: [Int]) -> Int {
    return problem(numbers, {$0.value > $1.value})
}

func problem2(_ numbers: [Int]) -> Int {
    return problem(numbers, {$0.value < $1.value})
}

func main() {
    let args = CommandLine.arguments
    guard args.count > 1 else {
        fputs("Usage: \(args[0]) <input-file>\n", stderr)
        exit(1)
    }

    let lines = readInput(args[1]).map{ Int($0)!}
    print(problem1(lines))
    print(problem2(lines))
}

main()