import Testing

@testable import SwiftPEG

struct SwiftCodeGen_ProducerProtocolTests {
    @Test
    func generateParser_emitProducerProtocol_true() throws {
        let grammar = makeGrammar([
            .init(name: "a", alts: [
                .init(namedItems: [
                    .item("'+'"),
                ]),
            ]),
            .init(name: "b", alts: [
                .init(
                    namedItems: [
                        .item("MUL"),
                        .item("a"),
                    ],
                    action: "action1()"
                ),
                .init(namedItems: [
                    .item("'-'"),
                ]),
            ]),
            .init(name: "aAndB", alts: [
                .init(namedItems: [
                    .item("a"),
                    .item("b"),
                ]),
                .init(namedItems: [
                    .item("a"),
                    .item("b"),
                    .item("a"),
                ]),
            ]),
        ])
        let tokens = [
            makeTokenDef(name: "ADD", literal: "+"),
            makeTokenDef(name: "MUL", literal: "*"),
            makeTokenDef(name: "SUB", literal: "-"),
        ]
        let sut = makeSut(grammar, tokens)

        let result = try sut.generateParser(
            settings: .default.with(\.emitProducerProtocol, value: true)
        )

        diffTest(expected: """
            // TestParser
            public protocol TestParserProducer {
                associatedtype Mark
                associatedtype Token
                associatedtype AProduction
                associatedtype BProduction
                associatedtype AAndBProduction

                func produce_a_alt1(_mark: Mark) throws -> AProduction
                func produce_b_alt1(_mark: Mark, mul: Token, a: AProduction) throws -> BProduction
                func produce_b_alt2(_mark: Mark) throws -> BProduction
                func produce_aAndB_alt1(_mark: Mark, a: AProduction, b: BProduction) throws -> AAndBProduction
                func produce_aAndB_alt2(_mark: Mark, a: AProduction, b: BProduction, a1: AProduction) throws -> AAndBProduction
            }

            public class DefaultTestParserProducer<RawTokenizer: RawTokenizerType>: TestParserProducer {
                public typealias Mark = Tokenizer<RawTokenizer>.Mark
                public typealias Token = Tokenizer<RawTokenizer>.Token
                public typealias AProduction = Node
                public typealias BProduction = Node
                public typealias AAndBProduction = Node

                public init() {
                }

                @inlinable
                public func produce_a_alt1(_mark: Mark) throws -> AProduction {
                    return Node()
                }

                @inlinable
                public func produce_b_alt1(_mark: Mark, mul: Token, a: AProduction) throws -> BProduction {
                    return action1()
                }

                @inlinable
                public func produce_b_alt2(_mark: Mark) throws -> BProduction {
                    return Node()
                }

                @inlinable
                public func produce_aAndB_alt1(_mark: Mark, a: AProduction, b: BProduction) throws -> AAndBProduction {
                    return Node()
                }

                @inlinable
                public func produce_aAndB_alt2(_mark: Mark, a: AProduction, b: BProduction, a1: AProduction) throws -> AAndBProduction {
                    return Node()
                }
            }

            extension TestParser {
                /// ```
                /// a:
                ///     | '+'
                ///     ;
                /// ```
                @memoized("a")
                @inlinable
                public func __a() throws -> Producer.AProduction? {
                    let _mark: Mark = self.mark()

                    if let _ = try self.expect(.ADD) {
                        return try _producer.produce_a_alt1(_mark: _mark)
                    }

                    self.restore(_mark)

                    return nil
                }

                /// ```
                /// b:
                ///     | MUL a {action1()}
                ///     | '-'
                ///     ;
                /// ```
                @memoized("b")
                @inlinable
                public func __b() throws -> Producer.BProduction? {
                    let _mark: Mark = self.mark()

                    if
                        let mul = try self.expect(.MUL),
                        let a = try self.a()
                    {
                        return try _producer.produce_b_alt1(_mark: _mark, mul: mul, a: a)
                    }

                    self.restore(_mark)

                    if let _ = try self.expect(.SUB) {
                        return try _producer.produce_b_alt2(_mark: _mark)
                    }

                    self.restore(_mark)

                    return nil
                }

                /// ```
                /// aAndB:
                ///     | a b
                ///     | a b a
                ///     ;
                /// ```
                @memoized("aAndB")
                @inlinable
                public func __aAndB() throws -> Producer.AAndBProduction? {
                    let _mark: Mark = self.mark()

                    if
                        let a = try self.a(),
                        let b = try self.b()
                    {
                        return try _producer.produce_aAndB_alt1(_mark: _mark, a: a, b: b)
                    }

                    self.restore(_mark)

                    if
                        let a = try self.a(),
                        let b = try self.b(),
                        let a1 = try self.a()
                    {
                        return try _producer.produce_aAndB_alt2(_mark: _mark, a: a, b: b, a1: a1)
                    }

                    self.restore(_mark)

                    return nil
                }
            }

            """).diff(result)
    }

    @Test
    func generateParser_emitProducerProtocol_true_escapesIdentifiers() throws {
        let grammar = makeGrammar([
            .init(name: "a", alts: [
                .init(namedItems: [
                    .item("inout"),
                ]),
                .init(namedItems: [
                    .item("in"),
                ]),
            ]),
        ])
        let tokens = [
            makeTokenDef(name: "inout", literal: "inout"),
        ]
        let sut = makeSut(grammar, tokens)

        let result = try sut.generateParser(
            settings: .default.with(\.emitProducerProtocol, value: true)
        )

        diffTest(expected: """
            // TestParser
            public protocol TestParserProducer {
                associatedtype Mark
                associatedtype Token
                associatedtype AProduction

                func produce_a_alt1(_mark: Mark, `inout`: Node) throws -> AProduction
                func produce_a_alt2(_mark: Mark, `in`: Node) throws -> AProduction
            }

            public class DefaultTestParserProducer<RawTokenizer: RawTokenizerType>: TestParserProducer {
                public typealias Mark = Tokenizer<RawTokenizer>.Mark
                public typealias Token = Tokenizer<RawTokenizer>.Token
                public typealias AProduction = Node

                public init() {
                }

                @inlinable
                public func produce_a_alt1(_mark: Mark, `inout`: Node) throws -> AProduction {
                    return `inout`
                }

                @inlinable
                public func produce_a_alt2(_mark: Mark, `in`: Node) throws -> AProduction {
                    return `in`
                }
            }

            extension TestParser {
                /// ```
                /// a:
                ///     | inout
                ///     | in
                ///     ;
                /// ```
                @memoized("a")
                @inlinable
                public func __a() throws -> Producer.AProduction? {
                    let _mark: Mark = self.mark()

                    if let `inout` = try self.`inout`() {
                        return try _producer.produce_a_alt1(_mark: _mark, `inout`: `inout`)
                    }

                    self.restore(_mark)

                    if let `in` = try self.`in`() {
                        return try _producer.produce_a_alt2(_mark: _mark, in: `in`)
                    }

                    self.restore(_mark)

                    return nil
                }
            }

            """).diff(result)
    }

    @Test
    func generateParser_emitProducerProtocol_true_optionalGroup() throws {
        let grammar = try parseInternalGrammar(#"""
        @parserName TestParser ;
        @token ADD ; @token MUL ;
        a: (ADD+)? ;
        """#, entryRuleName: "a")
        let tokens = [
            makeTokenDef(name: "ADD", literal: "+"),
        ]
        let sut = makeSut(grammar, tokens)

        let result = try sut.generateParser(
            settings: .default.with(\.emitProducerProtocol, value: true)
        )

        diffTest(expected: """
            public protocol TestParserProducer {
                associatedtype Mark
                associatedtype Token
                associatedtype AProduction

                func produce_a_alt1(_mark: Mark, add: [Token]?) throws -> AProduction
            }

            public class DefaultTestParserProducer<RawTokenizer: RawTokenizerType>: TestParserProducer {
                public typealias Mark = Tokenizer<RawTokenizer>.Mark
                public typealias Token = Tokenizer<RawTokenizer>.Token
                public typealias AProduction = Node

                public init() {
                }

                @inlinable
                public func produce_a_alt1(_mark: Mark, add: [Token]?) throws -> AProduction {
                    return add
                }
            }

            extension TestParser {
                /// ```
                /// a:
                ///     | (ADD+)?
                ///     ;
                /// ```
                @memoized("a")
                @inlinable
                public func __a() throws -> Producer.AProduction? {
                    let _mark: Mark = self.mark()

                    if case let add = try self._a__group_() {
                        return try _producer.produce_a_alt1(_mark: _mark, add: add)
                    }

                    self.restore(_mark)

                    return nil
                }

                /// ```
                /// _a__group_[[Token]]:
                ///     | ADD+ { add }
                ///     ;
                /// ```
                @memoized("_a__group_")
                @inlinable
                public func ___a__group_() throws -> [Token]? {
                    let _mark: Mark = self.mark()

                    if
                        let add = try self.repeatOneOrMore({
                            try self.expect(.ADD)
                        })
                    {
                        return add
                    }

                    self.restore(_mark)

                    return nil
                }
            }

            """).diff(result)
    }

    @Test
    func generateParser_emitProducerProtocol_true_emitVoidProducer_true() throws {
        let grammar = try parseInternalGrammar(#"""
        @parserName TestParser ;
        @token ADD ; @token MUL ;
        a: (ADD+)? ;
        """#, entryRuleName: "a")
        let tokens = [
            makeTokenDef(name: "ADD", literal: "+"),
        ]
        let sut = makeSut(grammar, tokens)

        let result = try sut.generateParser(
            settings: .default
                .with(\.emitProducerProtocol, value: true)
                .with(\.emitVoidProducer, value: true)
        )

        diffTest(expected: """
            public protocol TestParserProducer {
                associatedtype Mark
                associatedtype Token
                associatedtype AProduction

                func produce_a_alt1(_mark: Mark, add: [Token]?) throws -> AProduction
            }

            public class DefaultTestParserProducer<RawTokenizer: RawTokenizerType>: TestParserProducer {
                public typealias Mark = Tokenizer<RawTokenizer>.Mark
                public typealias Token = Tokenizer<RawTokenizer>.Token
                public typealias AProduction = Node

                public init() {
                }

                @inlinable
                public func produce_a_alt1(_mark: Mark, add: [Token]?) throws -> AProduction {
                    return add
                }
            }

            public class VoidTestParserProducer<RawTokenizer: RawTokenizerType>: TestParserProducer {
                public typealias Mark = Tokenizer<RawTokenizer>.Mark
                public typealias Token = Tokenizer<RawTokenizer>.Token
                public typealias AProduction = Void

                public init() {
                }

                @inlinable
                public func produce_a_alt1(_mark: Mark, add: [Token]?) throws -> AProduction {
                }
            }

            extension TestParser {
                /// ```
                /// a:
                ///     | (ADD+)?
                ///     ;
                /// ```
                @memoized("a")
                @inlinable
                public func __a() throws -> Producer.AProduction? {
                    let _mark: Mark = self.mark()

                    if case let add = try self._a__group_() {
                        return try _producer.produce_a_alt1(_mark: _mark, add: add)
                    }

                    self.restore(_mark)

                    return nil
                }

                /// ```
                /// _a__group_[[Token]]:
                ///     | ADD+ { add }
                ///     ;
                /// ```
                @memoized("_a__group_")
                @inlinable
                public func ___a__group_() throws -> [Token]? {
                    let _mark: Mark = self.mark()

                    if
                        let add = try self.repeatOneOrMore({
                            try self.expect(.ADD)
                        })
                    {
                        return add
                    }

                    self.restore(_mark)

                    return nil
                }
            }

            """).diff(result)
    }
}

// MARK: - Test internals

private func makeSut(
    _ grammar: InternalGrammar.Grammar,
    _ tokens: [InternalGrammar.TokenDefinition] = [],
    _ tokenChannels: [InternalGrammar.TokenChannel] = []
) -> SwiftCodeGen {
    SwiftCodeGen(grammar: grammar, tokenDefinitions: tokens, tokenChannels: tokenChannels)
}

private func makeGrammar(
    parserName: String = "TestParser",
    parserHeader: String = "// TestParser",
    _ rules: [InternalGrammar.Rule],
    metas: [InternalGrammar.MetaProperty] = []
) -> InternalGrammar.Grammar {
    .init(
        metas: [
            .init(name: SwiftCodeGen.parserHeader, value: .string(parserHeader)),
            .init(name: SwiftCodeGen.parserName, value: .string(parserName)),
        ] + metas,
        rules: rules
    )
}

private func makeTokenDefs(
    _ tokens: [InternalGrammar.TokenDefinition]
) -> [InternalGrammar.TokenDefinition] {
    return tokens
}

private func makeTokenDef(
    name: String,
    isFragment: Bool = false,
    tokenCodeReference: String? = nil,
    literal: String
) -> InternalGrammar.TokenDefinition {
    .init(name: name, isFragment: isFragment, tokenCodeReference: tokenCodeReference, tokenSyntax: .init(stringLiteral: literal))
}

private func makeTokenDef(
    name: String,
    isFragment: Bool = false,
    tokenCodeReference: String? = nil,
    tokenSyntax: CommonAbstract.TokenSyntax?
) -> InternalGrammar.TokenDefinition {
    .init(name: name, isFragment: isFragment, tokenCodeReference: tokenCodeReference, tokenSyntax: tokenSyntax)
}

private func parseInternalGrammar(
    _ grammar: String,
    entryRuleName: String = "start",
    file: StaticString = #file,
    line: UInt = #line
) throws -> InternalGrammar.Grammar {
    let grammar = try parseGrammar(grammar, file: file, line: line)

    let processor = GrammarProcessor(delegate: nil)
    return try processor.process(grammar, entryRuleName: entryRuleName).grammar
}
