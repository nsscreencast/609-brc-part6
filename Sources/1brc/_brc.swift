import Foundation
import Darwin

struct Entry {
    var min: Int
    var max: Int
    var sum: Int64
    var count: Int

    var mean: Double {
        Double(sum) / Double(count) / 10
    }

    init(min: Int = .max, max: Int = .min, sum: Int64 = 0, count: Int = 0) {
        self.min = min
        self.max = max
        self.sum = sum
        self.count = count
    }
}

extension Entry: CustomStringConvertible {
    var description: String {
        let min = Float(self.min) / 10
        let max = Float(self.max) / 10
        return String(format: "%%.1f/%.1f/%.1f", min, max, mean)
    }
}

typealias Results = [CityKey: Entry]

struct CityKey: Hashable {
    // only safe while the mmap is alive
    let ptr: UnsafePointer<UInt8>
    let count: Int
    let precomputedHash: UInt64

    func hash(into hasher: inout Hasher) {
        hasher.combine(precomputedHash)
    }

    static func ==(lhs: CityKey, rhs: CityKey) -> Bool {
        lhs.count == rhs.count &&
            memcmp(lhs.ptr, rhs.ptr, lhs.count) == 0
    }
}

struct CityName: CustomStringConvertible {
    init(cityKey: CityKey) {
        cityName = String(decoding: UnsafeBufferPointer(start: cityKey.ptr, count: cityKey.count), as: UTF8.self)
    }

    let cityName: String

    var description: String { cityName }
}

@main
struct _brc {
    static func main() throws {
        let path = getenv("INPUT_FILE").flatMap { String(cString: $0) } ?? "measurements.txt"
        precondition(FileManager.default.fileExists(atPath: path))

        let attrs = try FileManager.default.attributesOfItem(atPath: path)
        let size = Int(attrs[.size] as! Int64)

        let fd = open(path, O_RDONLY)
        let ptr = mmap(nil, size, PROT_READ, MAP_PRIVATE, fd, 0)!
        madvise(ptr, size, MADV_SEQUENTIAL)
        defer {
            munmap(ptr, size)
            close(fd)
        }

        let buffer = UnsafeBufferPointer(start: ptr.assumingMemoryBound(to: UInt8.self), count: size)

        let formatter = ByteCountFormatter()
        print("File is: \(formatter.string(fromByteCount: Int64(size)))")

        var results: Results = [:]
        processResults(buffer, results: &results)

        let lines = results.map { key, value in
            "\(CityName(cityKey: key))=\(value)"
        }

        for line in lines.sorted() {
            print(line)
        }
    }

    static func processResults(_ buffer: UnsafeBufferPointer<UInt8>, results: inout Results) {
        let base = buffer.baseAddress!
        var pos = 0
        while true {
            // guard let (semiIndex, newlineIndex) = findNextSIMDSemiNewLine(in: buffer, from: pos) else { break }
            guard let semiPointer = memchr(base + pos, Int32(UInt8.semicolon), buffer.count - pos) else { return }
            guard let newlinePointer = memchr(base + pos, Int32(UInt8.newLineByte), buffer.count - pos) else { return }

            let cityStart = pos
            let rawptr = UnsafeMutableRawPointer(mutating: base)
            let cityLength = abs(semiPointer.distance(to: rawptr.advanced(by: pos)))

            let cityKey = CityKey(
                ptr: buffer.baseAddress!.advanced(by: cityStart),
                count: cityLength,
                precomputedHash: fnvHash(base + cityStart, count: cityLength)
            )

            pos = cityLength + 1

            let newlineIndex = abs(newlinePointer.distance(to: rawptr))
            let temperatureBytes = buffer[pos..<newlineIndex]
            pos = newlineIndex + 1

            // 16.2 -> 162 / 10
            // Float(String(decoding: temperatureBytes, as: UTF8.self))!
            let temperature: Int = parseTemperature(temperatureBytes)
            var entry = results[cityKey] ?? Entry()
            entry.count += 1
            entry.min = min(entry.min, temperature)
            entry.max = max(entry.max, temperature)
            entry.sum += Int64(temperature)
            results[cityKey] = entry
        }
    }

    @inline(__always)
    static func parseTemperature(_ slice: Slice<UnsafeBufferPointer<UInt8>>) -> Int {
        // 1.0
        // -1.0
        // 12.5
        // -12.5
        var value = 0
        var pos = slice.startIndex
        let isNegative = slice[pos] == .minus
        if isNegative {
            pos = slice.index(after: pos)
        }
        let zeroHex: UInt8 = 0x30
        while pos < slice.endIndex {
            defer { pos = slice.index(after: pos) }
            let char = slice[pos]
            if char == .period {
                continue
            }

            let digit = char &- zeroHex
            value &*= 10
            value &+= Int(digit)
        }

        return isNegative ? -value : value
    }

    @inline(__always)
    static func findNextSIMDSemiNewLine(in buffer: UnsafeBufferPointer<UInt8>, from position: Int) -> (Int, Int)? {
        let chunkSize = 32
        let count = buffer.count
        let base = buffer.baseAddress!
        var pos = position

        let semis = SIMD32<UInt8>(repeating: .semicolon)
        let newlines = SIMD32<UInt8>(repeating: .newLineByte)

        var foundSemi: Int?

        while pos < count - chunkSize {
            let chunk = UnsafeRawPointer(base).loadUnaligned(fromByteOffset: pos, as: SIMD32<UInt8>.self)
            let maskSemis = chunk .== semis

            if foundSemi == nil {
                if any(maskSemis) {
                    // we found a semicolon
                    for lane in 0..<chunkSize {
                        if maskSemis[lane] {
                            foundSemi = pos + lane
                            break
                        }
                    }
                }
            }

            if let foundSemi {
                let maskNewLines = chunk .== newlines
                if any(maskNewLines) {
                    for lane in 0..<chunkSize {
                        if maskNewLines[lane] {
                            let foundNewline = pos + lane
                            return (foundSemi, foundNewline)
                        }
                    }
                }
            }

            pos += chunkSize
        }

        // slower path

        if let semi = foundSemi ?? findNext(byte: .semicolon, in: buffer, from: pos) {
            // must find a new line here
            let newline = findNext(byte: .newLineByte, in: buffer, from: pos)!

            return (semi, newline)
        } else {
            return nil
        }
    }

    static func findNextSIMD(target: UInt8, in buffer: UnsafeBufferPointer<UInt8>, from position: Int) -> Int? {
        let chunkSize = 32
        let count = buffer.count
        let base = buffer.baseAddress!
        var pos = position

        let needle = SIMD32<UInt8>(repeating: target)
        while pos < count - chunkSize {
            let chunk = UnsafeRawPointer(base).loadUnaligned(fromByteOffset: pos, as: SIMD32<UInt8>.self)
            let mask = needle .== chunk
            if any(mask) {
                // we found it
                for lane in 0..<chunkSize {
                    if mask[lane] {
                        return pos + lane
                    }
                }
            }
            pos += chunkSize
        }

        // slower path
        return findNext(byte: target, in: buffer, from: pos)
    }

    static func findNext(byte: UInt8, in buffer: UnsafeBufferPointer<UInt8>, from position: Int) -> Int? {
        // if x == y
        // if x + 0 == y
        // if x + 1 == y
        // if x + 2 == y
        // if x + 3 == y
        // [0, 1, 0, 0]
        for index in position..<buffer.count {
            if buffer[index] == byte {
                return index
            }
        }

        return nil
    }
}

extension UInt8 {
    static let newLineByte: UInt8 = 0x0a
    static let semicolon: UInt8 = 0x3b
    static let minus: UInt8 = 0x2d
    static let period: UInt8 = 0x2e
}

/// sdbm hash of the string contents
///
/// As defined by http://www.cse.yorku.ca/~oz/hash.html
func sdbmHash(_ slice: any Sequence<UInt8>) -> UInt64 {
    var hash: UInt64 = 0

    for c in slice {
        // opt into overflow with ampersand-prefixed operators
        hash = UInt64(c) &+ (hash << 6) &+ (hash << 16) &- hash
    }

    return hash
}

// https://en.wikipedia.org/wiki/Fowler–Noll–Vo_hash_function
func fnvHash(_ pointer: UnsafePointer<UInt8>, count: Int) -> UInt64 {
    let FNVPrime: UInt64 = 1099511628211
    let FNVOffsetBasis: UInt64 = 14695981039346656037

    var hash: UInt64 = FNVOffsetBasis

    for i in 0..<count {
        hash = (hash ^ UInt64(pointer[i])) &* FNVPrime
    }

    return hash
}
