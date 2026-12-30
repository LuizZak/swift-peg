import Testing

@testable import SwiftPEG

struct GrammarProcessorTests {
    @Test
    func ruleDependencyGraph() throws {
        let grammar = try parseGrammar("""
        start: a ;
        a: b | c ;
        b: 'b' c ;
        c: a 'c' | 'c' ;
        d: e d | 'd' ;
        e: 'e' ;
        """)
        let sut = makeSut()

        let result = try sut.process(grammar)

        assertEqual(result.ruleDependencyGraph.nodes, [
            "start", "a", "b", "c", "d", "e",
        ])
        assertEqual(result.ruleDependencyGraph.edges, [
            makeEdge("start", "a"),
            makeEdge("a", "b"),
            makeEdge("b", "c"),
            makeEdge("c", "a"),
            makeEdge("a", "c"),
            makeEdge("d", "e"),
            makeEdge("d", "d"),
        ])
    }

    @Test
    func anyToken() throws {
        let atom = makeAtom(ident: "ANY", identity: .unresolved)
        let start = makeRule(name: "start", [
            makeAlt([ makeNamedItem(atom: atom) ]),
        ])
        let grammar = makeGrammar(
            metas: [
                makeMeta(name: "anyToken", identifier: "ANY"),
            ],
            [start]
        )
        let sut = makeSut()

        let result = try sut.process(grammar)

        assertEmpty(sut.diagnostics)
        assertEqual(atom.identity, .anyToken)
        switch result.grammar.rules[0].alts[0].namedItems[0] {
        case .item(_, .atom(.anyToken), _):
            success()
        default:
            fail("Expected atom to be identified as InternalGrammar.Atom.anyToken, found \(result.grammar.rules[0].alts[0].namedItems[0])")
        }
    }

    @Test
    func errorInvalidNamedItem() throws {
        let start = makeRule(name: "start", [
            makeAlt([ makeNamedItem(name: "_a", "a") ]),
        ])
        let grammar = makeGrammar(
            metas: [
                makeMeta(name: "token", identifier: "a"),
            ],
            [start]
        )
        let sut = makeSut()

        assertThrows({ try sut.process(grammar) })

        assertCount(sut.errors, 1)
        assertEqual(sut.test_errorMessages(), """
            Named item '_a' @ <unknown location> is not valid: Names cannot start with '_'
            """)
    }

    @Test
    func errorUnknownReference() throws {
        let start = makeRule(name: "start", [
            makeAlt([ makeNamedItem("a") ]),
        ])
        let grammar = makeGrammar(
            metas: [],
            [start]
        )
        let sut = makeSut()

        assertThrows({ try sut.process(grammar) })

        assertCount(sut.errors, 1)
        assertEqual(sut.test_errorMessages(), """
            Reference to unknown identifier 'a' @ <unknown location> in rule 'start'. \
            Did you forget to forward-declare a token with '@token a;' or define \
            it in '@tokensFile "<file.tokens>"'?
            """)
    }

    @Test
    func errorInvalidParameterReference_expectsZeroFoundOne() throws {
        let start = makeRule(name: "start", [
            makeAlt([ makeNamedItem("a", parameters: makeAtomParameters([makeAtomParameter(label: "a", action: "b")])) ]),
        ])
        let a = makeRule(name: "a", [
            makeAlt([ makeNamedItem("b") ])
        ])
        let grammar = makeGrammar(
            metas: [
                makeMeta(name: "anyToken", identifier: "b"),
            ],
            [start, a]
        )
        let sut = makeSut()

        assertThrows({ try sut.process(grammar) })

        assertCount(sut.errors, 1)
        assertEqual(sut.test_errorMessages(), """
            Invalid parameter reference: expected 0, found 1 parameter(s). @ 'a' @ <unknown location> in rule 'start'.
            """)
    }

    @Test
    func errorInvalidParameterReference_expectsOneFoundZero() throws {
        let start = makeRule(name: "start", [
            makeAlt([ makeNamedItem("a") ]),
        ])
        let a = makeRule(name: "a", parameters: makeRuleParameters([makeRuleParameter(name: "a", swiftType: .typeName("Int"))]), [
            makeAlt([ makeNamedItem("b") ])
        ])
        let grammar = makeGrammar(
            metas: [
                makeMeta(name: "anyToken", identifier: "b"),
            ],
            [start, a]
        )
        let sut = makeSut()

        assertThrows({ try sut.process(grammar) })

        assertCount(sut.errors, 1)
        assertEqual(sut.test_errorMessages(), """
            Invalid parameter reference: expected 1, found none. @ 'a' @ <unknown location> in rule 'start'.
            """)
    }

    @Test
    func errorInvalidParameterReference_parameterizedTokenReference() throws {
        let start = makeRule(name: "start", [
            makeAlt([ makeNamedItem("b", parameters: makeAtomParameters([makeAtomParameter(label: "a", action: "b")])) ]),
        ])
        let grammar = makeGrammar(
            metas: [
                makeMeta(name: "anyToken", identifier: "b"),
            ],
            [start]
        )
        let sut = makeSut()

        assertThrows({ try sut.process(grammar) })

        assertCount(sut.errors, 1)
        assertEqual(sut.test_errorMessages(), """
            Invalid parameter reference: tokens cannot be parameterized @ 'b' @ <unknown location> in rule 'start'.
            """)
    }

    @Test
    func errorInvalidParameterReference_mismatchedLabels() throws {
        let start = makeRule(name: "start", [
            makeAlt([ makeNamedItem("a", parameters: makeAtomParameters([makeAtomParameter(label: "b", action: "c")])) ]),
        ])
        let a = makeRule(name: "a", parameters: makeRuleParameters([makeRuleParameter(name: "a", swiftType: .typeName("Int"))]), [
            makeAlt([ makeNamedItem("b") ])
        ])
        let grammar = makeGrammar(
            metas: [
                makeMeta(name: "anyToken", identifier: "b"),
            ],
            [start, a]
        )
        let sut = makeSut()

        assertThrows({ try sut.process(grammar) })

        assertCount(sut.errors, 1)
        assertEqual(sut.test_errorMessages(), """
            Invalid parameter reference: expected label 'a', found 'b'. @ 'a' @ <unknown location> in rule 'start'.
            """)
    }

    @Test
    func errorFragmentReferenceInParser() throws {
        let delegate = stubDelegate(tokensFile: """
        %a: 'a' ;
        """)
        let start = makeRule(name: "start", [
            makeAlt([ makeNamedItem("a") ]),
        ])
        let grammar = makeGrammar(
            metas: [
                makeMeta(name: "tokensFile", string: "")
            ],
            [start]
        )
        let sut = makeSut(delegate)

        assertThrows({ try sut.process(grammar) })

        assertCount(sut.errors, 1)
        assertEqual(sut.test_errorMessages(), """
            Reference to token fragment 'a' @ <unknown location> found in parser in rule 'start'. \
            Token fragments cannot be referred by the parser, and can only be used as part of definition of tokens.
            """)
    }

    @Test
    func diagnoseFragmentSpecifiesStaticToken() throws {
        let delegate = stubDelegate(tokensFile: """
        $a: 'a' ;
        %b[".b"]: 'b' ;
        """)
        let start = makeRule(name: "start", [
            makeAlt([ makeNamedItem("a") ]),
        ])
        let grammar = makeGrammar(
            metas: [
                makeMeta(name: "tokensFile", string: "")
            ],
            [start]
        )
        let sut = makeSut(delegate)

        _=try assertNoThrow({ try sut.process(grammar) })

        assertCount(sut.diagnostics, 1)
        assertEqual(sut.test_diagnosticMessages(), """
            Token fragment %b @ line 2 column 1 specifies a static token value, which is not relevant for fragments and will be ignored.
            """)
    }

    @Test
    func diagnoseAnyToken_noValue() throws {
        let start = makeRule(name: "start", [
            makeAlt([ makeNamedItem("a") ]),
        ])
        let grammar = makeGrammar(
            metas: [
                makeMeta(name: "anyToken"),
                // Non-rule identifiers must be declared as tokens
                makeMeta(name: "token", identifier: "a"),
            ],
            [start]
        )
        let sut = makeSut()

        _=try sut.process(grammar)

        assertCount(sut.diagnostics, 1)
        assertEqual(sut.test_diagnosticMessages(), """
            Unexpected value '<empty>' for @anyToken: expected: An identifier: A unique identifier for the any token reference.
            """)
    }

    @Test
    func diagnoseAnyToken_stringValue() throws {
        let start = makeRule(name: "start", [
            makeAlt([ makeNamedItem("a") ]),
        ])
        let grammar = makeGrammar(
            metas: [
                makeMeta(name: "anyToken", string: "a"),
                // Non-rule identifiers must be declared as tokens
                makeMeta(name: "token", identifier: "a"),
            ],
            [start]
        )
        let sut = makeSut()

        _=try sut.process(grammar)

        assertCount(sut.diagnostics, 1)
        assertEqual(sut.test_diagnosticMessages(), """
            Unexpected value '"a"' for @anyToken: expected: An identifier: A unique identifier for the any token reference.
            """)
    }

    @Test
    func diagnoseRedefinedToken() throws {
        let grammarString = """
        @token a ;
        @token b ;

        @token a ;
        @token a ;
        @token b ;

        start: a ;
        """
        let grammar = try parseGrammar(grammarString)
        let sut = makeSut()

        _ = try sut.process(grammar)

        let diags = sut.test_diagnosticsCount(where: { diag in
            switch diag {
            case .metaPropertyDiagnostic:
                return true
            default:
                return false
            }
        })
        assertEqual(diags, 3)
        assertEqual(sut.test_diagnosticMessages(), """
            @token with value 'a' @ line 4 column 1 has been declared at least once @ line 1 column 1.
            @token with value 'a' @ line 5 column 1 has been declared at least once @ line 1 column 1.
            @token with value 'b' @ line 6 column 1 has been declared at least once @ line 2 column 1.
            """)
    }

    @Test
    func diagnoseCutInLastAlt() throws {
        let grammarString = """
        @token A ;
        start:
            | a ~ a
            | a b
            ;
        a: A ;
        b:
            | a ~ a
            ;
        """
        let grammar = try parseGrammar(grammarString)
        let sut = makeSut()

        _ = try sut.process(grammar)

        assertEqual(sut.test_diagnosticMessages(), """
            Cut within last alt in rule 'b' is redundant: Cuts triggered here don't skip any alt.
            """)
    }

    @Test
    func diagnoseNonStandardRepetitionAsLastItem() throws {
        let grammarString = """
        @token A ; @token B ; @token C ;
        start:
            | a b c d a+>
            | a b c d (a b c d a+< | a b c a+> | a b a*< | a a*>)
            | a b c a+<
            | a b c [a b c d a+< | a b c a+> | a b a*< | a a*>]
            | a b a*>
            | a a*<
            ;
        a: A ;
        b: B ;
        c: C ;
        d: c C ;
        """
        let grammar = try parseGrammar(grammarString)
        let sut = makeSut()

        _ = try sut.process(grammar)

        assertEqual(sut.test_diagnosticMessages(), """
            Maximal repetition 'a+>' in rule 'start' @ line 3 column 15 at the end of an alternative will behave as a standard repetition.
            Minimal repetition 'a+<' in rule 'start' @ line 4 column 24 at the end of an alternative will behave as a standard repetition.
            Maximal repetition 'a+>' in rule 'start' @ line 4 column 36 at the end of an alternative will behave as a standard repetition.
            Minimal repetition 'a*<' in rule 'start' @ line 4 column 46 at the end of an alternative will behave as a standard repetition.
            Maximal repetition 'a*>' in rule 'start' @ line 4 column 54 at the end of an alternative will behave as a standard repetition.
            Minimal repetition 'a+<' in rule 'start' @ line 5 column 13 at the end of an alternative will behave as a standard repetition.
            Minimal repetition 'a+<' in rule 'start' @ line 6 column 22 at the end of an alternative will behave as a standard repetition.
            Maximal repetition 'a+>' in rule 'start' @ line 6 column 34 at the end of an alternative will behave as a standard repetition.
            Minimal repetition 'a*<' in rule 'start' @ line 6 column 44 at the end of an alternative will behave as a standard repetition.
            Maximal repetition 'a*>' in rule 'start' @ line 6 column 52 at the end of an alternative will behave as a standard repetition.
            Maximal repetition 'a*>' in rule 'start' @ line 7 column 11 at the end of an alternative will behave as a standard repetition.
            Minimal repetition 'a*<' in rule 'start' @ line 8 column 9 at the end of an alternative will behave as a standard repetition.
            """)
    }

    @Test
    func diagnoseNonStandardRepetitionAsLastNonNullableItem() throws {
        let grammarString = """
        @token A ; @token B ; @token C ;
        start:
            | e
            | f
            | g
            | h
            | i
            | j
            | k
            | l
            | m
            | n
            | o
            | p
            | q
            | r
            ;
        a: A ;
        b: B ;
        c: C ;
        d: c C ;
        e: a+> b? c* ;
        f: a+> (b c d)? ;
        g: a+> (b+ c d*)? ;
        h: a+> (b* c? d*)+ ;
        i: a+< b? c* ;
        j: a+< (b c d)? ;
        k: a+< (b+ c d*)? ;
        l: b a*> b? c* ;
        m: a*> (b c d)? ;
        n: a*> (b* c d+)? ;
        o: a*< b? c* ;
        p: a*< (b c d)? ;
        q: a*< (b* c d*)? ;
        r: a (b*> c? d*) ;
        """
        let grammar = try parseGrammar(grammarString)
        let sut = makeSut()

        _ = try sut.process(grammar)

        assertEqual(sut.test_diagnosticMessages(), """
            Maximal repetition 'a+>' in rule 'e' @ line 22 column 4 before nullable productions 'b? c*' will always succeed before the remaining productions.
            Maximal repetition 'a+>' in rule 'f' @ line 23 column 4 before nullable productions '(b c d)?' will always succeed before the remaining productions.
            Maximal repetition 'a+>' in rule 'g' @ line 24 column 4 before nullable productions '(b+ c d*)?' will always succeed before the remaining productions.
            Maximal repetition 'a+>' in rule 'h' @ line 25 column 4 before nullable productions '(b* c? d*)+' will always succeed before the remaining productions.
            Minimal repetition 'a+<' in rule 'i' @ line 26 column 4 before nullable productions 'b? c*' will always succeed before the remaining productions.
            Minimal repetition 'a+<' in rule 'j' @ line 27 column 4 before nullable productions '(b c d)?' will always succeed before the remaining productions.
            Minimal repetition 'a+<' in rule 'k' @ line 28 column 4 before nullable productions '(b+ c d*)?' will always succeed before the remaining productions.
            Maximal repetition 'a*>' in rule 'l' @ line 29 column 6 before nullable productions 'b? c*' will always succeed before the remaining productions.
            Maximal repetition 'a*>' in rule 'm' @ line 30 column 4 before nullable productions '(b c d)?' will always succeed before the remaining productions.
            Maximal repetition 'a*>' in rule 'n' @ line 31 column 4 before nullable productions '(b* c d+)?' will always succeed before the remaining productions.
            Minimal repetition 'a*<' in rule 'o' @ line 32 column 4 before nullable productions 'b? c*' will always succeed before the remaining productions.
            Minimal repetition 'a*<' in rule 'p' @ line 33 column 4 before nullable productions '(b c d)?' will always succeed before the remaining productions.
            Minimal repetition 'a*<' in rule 'q' @ line 34 column 4 before nullable productions '(b* c d*)?' will always succeed before the remaining productions.
            Maximal repetition 'b*>' in rule 'r' @ line 35 column 7 before nullable productions 'c? d*' will always succeed before the remaining productions.
            """)
    }

    @Test
    func diagnoseRepeatedAltLabel() throws {
        let grammarString = """
        @token A ; @token B ; @token C ;
        start:
            | a: a
            | b: b
            | a: c
            ;
        a: A ;
        b: B ;
        c: c: (c: C C | c: C) ;
        """
        let grammar = try parseGrammar(grammarString)
        let sut = makeSut()

        _ = try sut.process(grammar)

        assertEqual(sut.test_diagnosticMessages(), """
            Alternatives have repeated label a @ line 5 column 7 defined before @ line 3 column 7 in rule SwiftPEG.SwiftPEGGrammar.RuleName @ line 2 column 1
            Alternatives have repeated label c @ line 9 column 17 defined before @ line 9 column 8 in rule SwiftPEG.SwiftPEGGrammar.RuleName @ line 9 column 1
            """)
    }

    @Test
    func diagnoseMemoizedInLeftRecursiveLeadRule() throws {
        let grammarString = """
        @token A ; @token B ;
        start: a ;
        [@memoized]
        a: a B | B ;
        """
        let grammar = try parseGrammar(grammarString)
        let sut = makeSut()

        _ = try sut.process(grammar)

        assertEqual(sut.test_diagnosticMessages(), """
            @memoized: Left-recursive lead rules are always memoized, attribute is redundant in rule 'a' @ line 3 column 1
            """)
    }

    @Test
    func diagnoseMemoizedInLeftRecursiveRule() throws {
        let grammarString = """
        @token A ; @token B ; @token C ;
        start: a ;
        a: c B | B ;
        [@memoized]
        c: a? C ;
        """
        let grammar = try parseGrammar(grammarString)
        let sut = makeSut()

        _ = try sut.process(grammar)

        assertEqual(sut.test_diagnosticMessages(), """
            @memoized: Rules that are part of left-recursive trees other than the lead recursive rule are never memoized, attribute will be ignored in rule 'c' @ line 4 column 1
            """)
    }
}

// MARK: - Test internals

private func stubDelegate(tokensFile: String) -> TestGrammarProcessorDelegate {
    let delegate = TestGrammarProcessorDelegate()
    delegate.grammarProcessor_loadTokensFileNamed_stub = { (_, _, _) in
        return tokensFile
    }

    return delegate
}

private func makeSut(_ delegate: GrammarProcessor.Delegate? = nil) -> GrammarProcessor {
    return GrammarProcessor(delegate: delegate)
}

private func makeGrammar(
    metas: [SwiftPEGGrammar.Meta] = [],
    _ rules: [SwiftPEGGrammar.Rule]
) -> SwiftPEGGrammar.Grammar {
    return SwiftPEGGrammar.Grammar(metas: metas, rules: rules)
}

private func makeMeta(name: String, identifier: String) -> SwiftPEGGrammar.Meta {
    SwiftPEGGrammar.Meta(
        name: makeIdent(name),
        value: SwiftPEGGrammar.MetaIdentifierValue(identifier: makeIdent(identifier))
    )
}

private func makeMeta(name: String, string: String) -> SwiftPEGGrammar.Meta {
    SwiftPEGGrammar.Meta(
        name: makeIdent(name),
        value: SwiftPEGGrammar.MetaStringValue(string: makeString(string))
    )
}

private func makeMeta(name: String) -> SwiftPEGGrammar.Meta {
    SwiftPEGGrammar.Meta(name: makeIdent(name), value: nil)
}

private func makeRule(name: String, parameters: SwiftPEGGrammar.RuleParameters? = nil, _ alts: [SwiftPEGGrammar.Alt]) -> SwiftPEGGrammar.Rule {
    SwiftPEGGrammar.Rule(
        name: .init(
            name: makeIdent(name),
            type: nil
        ),
        parameters: parameters,
        action: nil,
        failAction: nil,
        alts: alts
    )
}

private func makeRuleParameters(_ parameters: [SwiftPEGGrammar.RuleParameter]) -> SwiftPEGGrammar.RuleParameters {
    .init(parameters: parameters)
}

private func makeRuleParameter(name: String, swiftType: CommonAbstract.SwiftType) -> SwiftPEGGrammar.RuleParameter {
    .init(
        name: .init(kind: .identifier, string: Substring(name)),
        type: swiftType
    )
}

private func makeAlt(_ items: [SwiftPEGGrammar.NamedItem]) -> SwiftPEGGrammar.Alt {
    SwiftPEGGrammar.Alt(
        namedItems: items,
        action: nil,
        failAction: nil
    )
}

private func makeNamedItem(name: String? = nil, _ ident: String, parameters: SwiftPEGGrammar.AtomParameters? = nil, identity: SwiftPEGGrammar.IdentAtom.Identity = .ruleName) -> SwiftPEGGrammar.NamedItem {
    makeNamedItem(
        name: name,
        atom: SwiftPEGGrammar.IdentAtom(
            identifier: makeIdent(ident),
            parameters: parameters,
            identity: identity
        )
    )
}

private func makeAtomParameters(_ parameters: [SwiftPEGGrammar.AtomParameter]) -> SwiftPEGGrammar.AtomParameters {
    .init(parameters: parameters)
}

private func makeAtomParameter(label: String, action: String) -> SwiftPEGGrammar.AtomParameter {
    .init(
        label: .init(kind: .identifier, string: Substring(label)),
        action: .init(attributes: [], balancedTokens: .init(pieces: [.literal(action)]))
    )
}

private func makeNamedItem(name: String? = nil, atom: SwiftPEGGrammar.Atom) -> SwiftPEGGrammar.NamedItem {
    .init(
        name: name.map(makeIdent),
        item: SwiftPEGGrammar.AtomItem(
            atom: atom
        ),
        type: nil,
        lookahead: nil
    )
}

private func makeAtom(ident: String, identity: SwiftPEGGrammar.IdentAtom.Identity = .unresolved) -> SwiftPEGGrammar.IdentAtom {
    SwiftPEGGrammar.IdentAtom(identifier: makeIdent(ident), parameters: nil, identity: identity)
}

private func makeIdent(_ ident: String) -> SwiftPEGGrammar.RawToken {
    .identifier(Substring(ident))
}

private func makeString(_ string: String) -> SwiftPEGGrammar.GrammarString {
    .init(pieces: [.literal(string)], quote: .doubleQuote, location: .invalid)
}

private func makeEdge(_ start: String, _ end: String) -> RuleDependencyGraph.Edge {
    .init(start: start, end: end)
}
