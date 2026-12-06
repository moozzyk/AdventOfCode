import Foundation

func readFile(_ path: String) -> String {
    guard let contents = try? String(contentsOfFile: path, encoding: .utf8) else {
        fputs("Could not read file: \(path)\n", stderr)
        exit(1)
    }
    return contents
}

func readLines(_ path: String) -> [String] {
    return readFile(path).split(separator: "\n", omittingEmptySubsequences: false).map(String.init)
}

func readGrid(_ path: String) -> [[Character]] {
    readLines(path).map {Array($0)}
}