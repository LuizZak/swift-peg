/// Type for tokens produced by a tokenizer.
///
/// Pairs a raw token and location from a raw tokenizer.
public struct Token<RawToken: RawTokenType>: Hashable, Sendable {
    public var rawToken: RawToken
    public var location: FileSourceLocation

    @inlinable
    public init(rawToken: RawToken, location: FileSourceLocation) {
        self.rawToken = rawToken
        self.location = location
    }

    @inlinable
    public init(_ token: (rawToken: RawToken, location: FileSourceLocation)) {
        self.init(rawToken: token.rawToken, location: token.location)
    }
}

extension Token: CustomStringConvertible where RawToken: CustomStringConvertible {
    /// Returns `rawToken.description`.
    @inlinable
    public var description: String {
        rawToken.description
    }
}
