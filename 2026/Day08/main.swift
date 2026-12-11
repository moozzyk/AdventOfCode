import Foundation

func problem1(_ seed: String, _ startPos: Int, _ length: Int) -> String {
    var s = seed
    for i in 1...1000 {
        s.append(String(s.dropFirst(i - 1).prefix(i).reversed()))
        if s.count > startPos + length {
            return String(s.dropFirst(startPos - 1).prefix(length))
        }
    }
    print("String to short")
    exit(1)
}


func main() {
    let args = CommandLine.arguments
    guard args.count > 1 else {
        fputs("Usage: \(args[0]) <input-file>\n", stderr)
        exit(1)
    }
    let lines = readLines(args[1])
    let seed = lines[0].components(separatedBy: " ")[1]
    let startPos = Int(lines[1].components(separatedBy: " ")[2])!
    let length = Int(lines[2].components(separatedBy: " ")[2])!
    print(problem1(seed, startPos, length))
}

main()