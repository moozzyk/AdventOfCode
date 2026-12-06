import Foundation

func testPrefix(_ code: [Character], _ prefixLen: Int) -> Bool {
    for currIdx in 0..<prefixLen {
        var c = code[currIdx]
        for i in stride(from: currIdx, to: code.count, by: prefixLen) {
            if c == "?" {
                c = code[i]
            } else if code[i] != "?" && c != code[i] {
                return false
            }
        }
    }
    return true
}

func minCost(_ code: [Character]) -> Int? {
    for prefixLen in 1...code.count {
        if testPrefix(code, prefixLen) {
            return prefixLen
        }
    }

    return nil
}

func problem1(_ lines: [String]) -> Int {
    return lines.map{ minCost(Array($0))! }.reduce(0, +)
}

func problem2(_ lines: [String]) -> Int {
    return minCost(Array(lines.joined()))!
}

func main() {
    let args = CommandLine.arguments
    guard args.count > 1 else {
        fputs("Usage: \(args[0]) <input-file>\n", stderr)
        exit(1)
    }

    let lines = readLines(args[1])
    print(problem1(lines))
    print(problem2(lines))
}

main()