import Foundation

enum Button {
    case ord(number: Int)
    case multiply(number: Int)
    case divide(number: Int)
    case replace(from: String, to: String)
    case oct
    case bksp
}

func createButton(_ button: [Character]) -> Button {
    if button[2] == "]" {
        return .ord(number: button[1].wholeNumberValue!)
    }
    if button[1] == "*" {
        return .multiply(number: button[2].wholeNumberValue!)
    }
    if button[1] == "/" {
        return .divide(number: button[2].wholeNumberValue!)
    }
    if button[2] == "-" {
        return .replace(from: String(button[1]), to: String(button[4]))
    }
    if button[1] == "o" {
        return .oct
    }
    if button[1] == "b" {
        return .bksp
    }

    print("Invalid button: \(button)")
    exit(1)
}

func parse(_ input: String) -> [Button] {
    return input.components(separatedBy: " ").map{ createButton(Array($0)) }
}

func recur(_ number: Int, _ buttons: [Button], _ level: Int, _ result: inout Set<Int>) {
    if level == 0 {
        result.insert(number)
        return
    }

    for button in buttons {
        switch button {
        case .ord(let n):
            recur(number * 10 + n, buttons, level - 1, &result)
        case.multiply(let n):
            recur(number * n, buttons, level - 1, &result)
        case.divide(let n):
            recur(number / n, buttons, level - 1, &result)
        case .replace(let from, let to):
            recur(Int(String(number).replacing(from, with: to))!, buttons, level - 1, &result)
        case .oct:
            recur(Int(String(number, radix: 8))!, buttons, level - 1, &result)
        case .bksp:
            recur(number / 10, buttons, level - 1, &result)
        }
    }
}

func problem1(_ buttons: [Button]) -> Int {
    var result = Set<Int>()
    recur(0, buttons, 3, &result)
    return result.reduce(0, +)
}

func recur2(_ number: Int, _ buttons: [Button], _ result: inout Set<Int>) {
    if result.contains(number) || number > 9999 {
        return
    }
    result.insert(number)

    for button in buttons {
        switch button {
        case .ord(let n):
            recur2(number * 10 + n, buttons, &result)
        case.multiply(let n):
            recur2(number * n, buttons, &result)
        case.divide(let n):
            recur2(number / n, buttons, &result)
        case .replace(let from, let to):
            recur2(Int(String(number).replacing(from, with: to))!, buttons, &result)
        case .oct:
            recur2(Int(String(number, radix: 8))!, buttons, &result)
        case .bksp:
            recur2(number / 10, buttons, &result)
        }
    }
}

func problem2(_ buttons: [Button]) -> Int {
    var result = Set<Int>()
    recur2(0, buttons, &result)
    return result.reduce(0, +)
}

func main() {
    let args = CommandLine.arguments
    guard args.count > 1 else {
        fputs("Usage: \(args[0]) <input-file>\n", stderr)
        exit(1)
    }

    let buttons = parse(readFile(args[1]))
    print(problem1(buttons))
    print(problem2(buttons))
}

main()