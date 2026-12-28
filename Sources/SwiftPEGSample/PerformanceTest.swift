import ArgumentParser
import SwiftPEG

struct PerformanceTest: ParsableCommand {
    @Flag(
        name: [.long, .customShort("s")],
        help: "Whether to use GrammarRawTokenizer instead of a built-in array-based tokenizer for the benchmark test."
    )
    var useStringBuffer: Bool = false

    func run() throws {
        print("Running benchmark...")

        let tokensToCopy: [String] = [
            "ruleA", "[", "Some", ".", "SwiftType", "<", "Int", ">", "]", ":",
                "|", "'a'", "{", " ", "someAction", ".", "abc", "(", ")", " ","}",
                "|", "'b'",
                "|", "'c'", "'d'", "'e'",
                "|", "'f'", "'g'", "'h'", "{", " ", "someAction", ".", "abc", "(", #""aStringValue""#, ")", " ","}",
                ";",
        ]
        let copies = 10_000

        if useStringBuffer {
            let tokenString = tokensToCopy.joined(separator: " ")
            let buffer = String(repeating: tokenString, count: copies)

            print("Parsing sample with \(buffer.count) characters...")
            try runParse(buffer)
        } else {
            let tokenCount = tokensToCopy.count * copies

            print("Parsing sample with \(tokenCount) tokens...")

            let parsedTokens: [GrammarParserToken] = tokensToCopy.map({
                var stream = StringStream(source: $0)
                return .from(stream: &stream)!
            })

            var tokens: [GrammarParserToken] = []
            tokens.reserveCapacity(tokenCount)
            for _ in 0..<copies {
                tokens.append(contentsOf: parsedTokens)
            }
            let tokenizer = arrayRawTokenizer(tokens)
            let parser = makeParser(tokenizer)

            try runParser(parser)
        }
    }

    func runParser<R: RawTokenizerType>(_ parser: GrammarParser<R>) throws {
        let stopwatch = Stopwatch.start()

        guard let result = try parser.grammar(), try parser.isEOF() else {
            throw parser.makeSyntaxError()
        }

        assert(result.rules.count == 10_000, "result.rules.count == 10_000")

        let duration = stopwatch.stop()
        print("Success! Parsed in \(String(format: "%.2lf", duration))s")
    }

    func runParse(_ source: String) throws {
        let stopwatch = Stopwatch.start()

        let (result, parser) = try GrammarParser.parseGrammar(source: source)

        guard let result = result, try parser.isEOF() else {
            throw parser.makeSyntaxError()
        }

        assert(result.rules.count == 10_000, "result.rules.count == 10_000")

        let duration = stopwatch.stop()
        print("Success! Parsed in \(String(format: "%.2lf", duration))s")
    }

    private func makeParser<Raw: RawTokenizerType>(_ tokenizer: Raw) -> GrammarParser<Raw> {
        return GrammarParser(raw: tokenizer)
    }

    private func arrayRawTokenizer(_ tokens: [String]) -> ArrayRawTokenizer<GrammarParserToken> {
        return ArrayRawTokenizer(tokens: tokens.map({ string in
            var stream = StringStream(source: string)
            return .from(stream: &stream)!
        }))
    }

    private func arrayRawTokenizer(_ tokens: [GrammarParserToken]) -> ArrayRawTokenizer<GrammarParserToken> {
        return ArrayRawTokenizer(tokens: tokens)
    }
}
