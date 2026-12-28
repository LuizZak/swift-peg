/// Protocol for types that sequentially produce raw tokens from some underlying
/// source. This type must be wrapped by a `Tokenizer` class in order to be used
/// by a parser.
public protocol RawTokenizerType {
    /// A type that indicates locations of tokens that are produced by this
    /// tokenizer.
    ///
    /// Normally used to diagnose parsing errors according to line/column or some
    /// other locatable, indexable value.
    typealias Location = FileSourceLocation

    /// The token type that this tokenizer produces.
    associatedtype RawToken: RawTokenType

    /// Error that can be raised by `next()`.
    associatedtype NextTokenError: Error = any Error

    /// Gets whether any more tokens can be consumed from this tokenizer.
    var isEOF: Bool { get }

    /// Requests the next token from this raw tokenizer, including its location.
    /// Returns `nil` to signal EOF for consumers.
    ///
    /// Errors can be thrown to indicate an unknown token type.
    mutating func next() throws(NextTokenError) -> (rawToken: RawToken, location: Location)?
}
