/// A terminal Token node.
@available(*, deprecated, message: "Use Token<RawToken> instead")
open class TokenNode<RawToken: RawTokenType>: Node  {
    /// The immutable token value associated with this node.
    public let rawToken: RawToken

    public override var shortDebugDescription: String { #""\#(rawToken.string)""# }

    public init(rawToken: RawToken, location: FileSourceLocation) {
        self.rawToken = rawToken

        super.init()

        self.location = location
    }

    public init(_ token: (rawToken: RawToken, location: FileSourceLocation)) {
        self.rawToken = token.rawToken

        super.init()

        self.location = token.location
    }

    public init(_ token: Token<RawToken>) {
        self.rawToken = token.rawToken

        super.init()

        self.location = token.location
    }
}
