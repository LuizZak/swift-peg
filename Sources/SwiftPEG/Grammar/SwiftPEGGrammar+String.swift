extension SwiftPEGGrammar {
    /// A string that was parsed from a grammar file.
    public struct GrammarString: Hashable, Sendable {
        internal var pieces: [Piece]
        internal var quote: Quote
        internal var location: any (Hashable & Comparable & Sendable)

        public init(
            pieces: [Piece],
            quote: Self.Quote,
            location: any (Hashable & Comparable & Sendable)
        ) {
            self.pieces = pieces
            self.quote = quote
            self.location = location
        }

        /// Returns the contents of this grammar string as a raw string, with all
        /// escape sequences expanded, and without quotes.
        public func rawContents() -> String {
            pieces.map(\.raw).joined()
        }

        /// Returns the contents of this grammar string as a Swift string literal.
        public func asStringLiteral() -> String {
            "\(quote.raw)\(pieces.map({ $0.escaped(self.quote) }).joined())\(quote.raw)"
        }

        public func hash(into hasher: inout Hasher) {
            hasher.combine(quote)
            hasher.combine(pieces)
        }

        public static func == (lhs: Self, rhs: Self) -> Bool {
            lhs.quote == rhs.quote && lhs.pieces == rhs.pieces
        }

        /// Attempts to construct a grammar string from a given string grammar
        /// token.
        ///
        /// Expects the token to contain matching surrounding quotes.
        ///
        /// Throws errors if the token is not of 'string' token kind, if the
        /// terminators surrounding the string are not recognized, or if the
        /// string contains unrecognized escape sequences.
        public static func fromStringToken(
            _ token: SwiftPEGGrammar.Token,
            _ location: any (Hashable & Comparable & Sendable)
        ) throws -> Self {

            guard token.kind == .string else {
                throw Error.unrecognizedStringToken
            }

            let section: Substring
            let quote: Quote

            if token.string.hasPrefix("\"\"\"") {
                // Triple quoted strings must ignore a leading newline immediately
                // after the opening quotes, if one is present
                if token.string.hasPrefix("\"\"\"\n") {
                    section = token.string.dropFirst(4).dropLast(3)
                } else {
                    section = token.string.dropFirst(3).dropLast(3)
                }

                quote = .tripleQuote
            } else if token.string.hasPrefix("\"") {
                section = token.string.dropFirst().dropLast()
                quote = .doubleQuote
            } else if token.string.hasPrefix("'") {
                section = token.string.dropFirst().dropLast()
                quote = .singleQuote
            } else {
                throw Error.unrecognizedTerminators(
                    String(token.string.prefix(1)), at: token.string.startIndex
                )
            }

            // Escape the string
            var pieces: [Piece] = []
            var stream = StringStream(source: section)
            stream.markSubstringStart()
            var inEscapeSequence = false
            while !stream.isEof {
                if inEscapeSequence {
                    switch stream.peek() {
                    case "\\":
                        pieces.append(.escapeSequence("\\"))
                        stream.advance()

                    case "n":
                        pieces.append(.escapeSequence("n"))
                        stream.advance()

                    case "r":
                        pieces.append(.escapeSequence("r"))
                        stream.advance()

                    case "t":
                        pieces.append(.escapeSequence("t"))
                        stream.advance()

                    case "(":
                        pieces.append(.literal(#"\("#))
                        stream.advance()

                    case "u":
                        stream.advance()

                        guard stream.advanceIfNext(character: "{") else {
                            throw Error.unknownEscapeSequence("\\u\(stream.peek())", at: stream.index)
                        }

                        stream.markSubstringStart()

                        while !stream.isEof, stream.isNextInRange("0"..."9") || stream.isNextInRange("a"..."f") || stream.isNextInRange("A"..."F") {
                            stream.advance()
                        }

                        let scalarString = stream.substring

                        guard
                            stream.advanceIfNext(character: "}"),
                            let scalarInt = Int(scalarString, radix: 16),
                            let scalar = UnicodeScalar(scalarInt)
                        else {
                            throw Error.invalidUnicodeCharacter("\\u{\(stream.substring)", at: stream.index)
                        }

                        pieces.append(.unicodeCharacter(scalar))

                    case _ where stream.advanceIfNext(quote.raw):
                        pieces.append(.escapeSequence(quote.raw))

                    default:
                        throw Error.unknownEscapeSequence("\\\(stream.peek())", at: stream.index)
                    }

                    inEscapeSequence = false
                    stream.markSubstringStart()
                } else if stream.isNext(character: "\\") {
                    pieces.append(.literal(String(stream.substring)))

                    stream.advance()
                    inEscapeSequence = true
                } else {
                    stream.advance()
                }
            }

            if inEscapeSequence {
                throw Error.emptyEscapeSequence(stream.index)
            }

            if stream.substringStartIndex < stream.index {
                pieces.append(.literal(String(stream.substring)))
            }

            return .init(pieces: pieces, quote: quote, location: location)
        }

        public static func fromStringToken<Raw>(
            _ token: Tokenizer<Raw>.Token
        ) throws -> Self where Raw.RawToken == SwiftPEGGrammar.Token {

            try .fromStringToken(token.rawToken, token.location)
        }

        /// Describes the quotes surrounding a grammar string literal.
        public enum Quote: Hashable, Sendable {
            case singleQuote
            case doubleQuote
            case tripleQuote

            var raw: String {
                switch self {
                case .singleQuote: "'"
                case .doubleQuote: "\""
                case .tripleQuote: "\"\"\""
                }
            }
        }

        /// A string segment piece.
        public enum Piece: Hashable, Sendable {
            case literal(String)
            case escapeSequence(String)
            case unicodeCharacter(UnicodeScalar)

            var raw: String {
                switch self {
                case .escapeSequence(let escape):
                    switch escape {
                    case "n": return "\n"
                    case "r": return "\r"
                    case "t": return "\t"
                    case "\"": return "\""
                    case "\"\"\"": return "\"\"\""
                    case "'": return "'"
                    case "\\": return "\\"
                    default:
                        fatalError("Unknown escape sequence \(escape)")
                    }

                case .literal(let literal):
                    return literal

                case .unicodeCharacter(let scalar):
                    return "\(Character(scalar))"
                }
            }

            func escaped(_ quote: GrammarString.Quote = .doubleQuote) -> String {
                switch self {
                case .escapeSequence(let escape):
                    return "\\\(escape)"

                case .unicodeCharacter(let scalar):
                    return "\\u{\(String(scalar.value, radix: 16))}"

                case .literal(let literal):
                    return literal
                }
            }
        }

        /// An error that can be raised when parsing a token with
        /// `GrammarString.fromStringToken()`.
        public enum Error: Swift.Error, CustomStringConvertible {
            /// Reports an escape sequence that was not recognized.
            case unknownEscapeSequence(String, at: String.Index)

            /// Reports a Unicode character escape code that is invalid.
            case invalidUnicodeCharacter(String, at: String.Index)

            /// Reports an escape sequence character that was not followed by
            /// any characters.
            case emptyEscapeSequence(String.Index)

            /// A token that is not a string token was provided.
            case unrecognizedStringToken

            /// The terminators within the string where not recognized.
            case unrecognizedTerminators(String, at: String.Index)

            public var description: String {
                switch self {
                case .unknownEscapeSequence(let sequence, _):
                    return "Unknown escape sequence \(sequence)"

                case .invalidUnicodeCharacter(let sequence, _):
                    return "Invalid Unicode character code \(sequence)"

                case .emptyEscapeSequence(_):
                    return "Found unexpected escape sequence being character at the end of a string"

                case .unrecognizedStringToken:
                    return "Expected token with kind SwiftPEGGrammar.Token.TokenKind._string"

                case .unrecognizedTerminators(let message, _):
                    return "Unrecognized string terminators: \(message)"
                }
            }
        }
    }
}
