import Foundation

func readInput(_ path: String) -> [String] {
    guard let contents = try? String(contentsOfFile: path, encoding: .utf8) else {
        fputs("Could not read file: \(path)\n", stderr)
        exit(1)
    }
    return contents.split(separator: "\n", omittingEmptySubsequences: false).map(String.init)
}
