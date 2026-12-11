import Testing

@testable import SwiftPEG

struct NodeWalkerTests {
    @Test
    func walk_terminates() throws {
        let grammar = try parseGrammar("""
        @token A ;
        start:
            | a ~ a
            | a b
            ;
        a: A ;
        b:
            | a ~ a
            ;
        """)
        let visitor = TestVisitor({ _ in })
        let sut = makeSut(visitor)

        sut.walk(grammar)
    }
}

// MARK: - Test Internals

private func makeSut<Visitor>(_ visitor: Visitor) -> NodeWalker<Visitor> {
    .init(visitor: visitor)
}

private class TestVisitor: SwiftPEGGrammar.GrammarNodeVisitorType {
    typealias VisitResult = Void
    typealias Closure = (Node) -> Void
    typealias VisitError = Never

    let closure: Closure

    init(_ closure: @escaping Closure) {
        self.closure = closure
    }

    func willVisit(_ node: Node) {
        closure(node)
    }
}
