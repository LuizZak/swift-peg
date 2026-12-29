@testable import SwiftPEG

class TestTokenizer<Raw: RawTokenizerType>: Tokenizer<Raw> {
    var next_callCount: Int = 0
    var next_calls: [Token<RawToken>?] = []
    override func next() throws(TokenizerError) -> Token<RawToken>? {
        let result = try super.next()
        next_callCount += 1
        next_calls.append(result)
        return result
    }

    var nextIfToken_callCount: Int = 0
    var nextIfToken_calls: [(RawToken, Token<RawToken>?)] = []
    override func nextIf(_ token: RawToken) throws(TokenizerError) -> Token<RawToken>? {
        let result = try super.nextIf(token)
        nextIfToken_callCount += 1
        nextIfToken_calls.append((token, result))
        return result
    }

    var nextIfTokenKind_callCount: Int = 0
    var nextIfTokenKind_calls: [(RawTokenKind, Token<RawToken>?)] = []
    override func nextIf(kind: RawTokenKind) throws(TokenizerError) -> Token<RawToken>? {
        let result = try super.nextIf(kind: kind)
        nextIfTokenKind_callCount += 1
        nextIfTokenKind_calls.append((kind, result))
        return result
    }

    var peekToken_callCount: Int = 0
    var peekToken_calls: [Token<RawToken>?] = []
    override func peekToken() throws(TokenizerError) -> Token<RawToken>? {
        let result = try super.peekToken()
        peekToken_callCount += 1
        peekToken_calls.append(result)
        return result
    }

    var mark_callCount: Int = 0
    var mark_calls: [Mark] = []
    override func mark() -> Mark {
        let result = super.mark()
        mark_callCount += 1
        mark_calls.append(result)
        return result
    }

    var restore_callCount: Int = 0
    var restore_calls: [Tokenizer<Raw>.Mark] = []
    override func restore(_ mark: Tokenizer<Raw>.Mark) {
        super.restore(mark)

        restore_callCount += 1
        restore_calls.append(mark)
    }
}
