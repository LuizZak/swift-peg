public extension GrammarParser where RawTokenizer == GrammarRawTokenizer {
    /// Attempts to parse a SwiftPEG Grammar file from a given input string.
    static func parseGrammar(source: String) throws -> (SwiftPEGGrammar.Grammar?, GrammarParser<GrammarRawTokenizer>) {
        let parser = makeParser(source: source)

        return (try parser.start(), parser)
    }

    /// Attempts to parse a SwiftPEG Grammar file from a given input string.
    static func makeParser(source: String) -> GrammarParser<GrammarRawTokenizer> {
        let tokenizer = GrammarRawTokenizer(source: source)
        let parser = GrammarParser(raw: tokenizer)

        return parser
    }
}
