import Foundation

func problem1(_ input: String) -> Int {
    let waypoint = Array("roygbv")
    var distances = [Character: [Character: Int]]()

    for i in 0..<waypoint.count {
        var tmp = [Character: Int]()
        for j in 0..<waypoint.count {
            if i == j {
                tmp[waypoint[j]] = waypoint.count
            } else {
                tmp[waypoint[j]] = (j - i + waypoint.count) % waypoint.count
            }
        }
        distances[waypoint[i]] = tmp
    }

    var current:Character = "r"
    var totalDistance = 0
    for c in input {
        totalDistance += distances[current]![c]!
        current = c
    }
    return totalDistance
}

func main() {
    let args = CommandLine.arguments
    guard args.count > 1 else {
        fputs("Usage: \(args[0]) <input-file>\n", stderr)
        exit(1)
    }

    let input = readFile(args[1])
    print(problem1(input))
}

main()
