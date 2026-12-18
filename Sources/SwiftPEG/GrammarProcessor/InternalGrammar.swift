public enum InternalGrammar {
    /// ```
    /// grammar:
    ///     | metas rules
    ///     | rules
    ///     ;
    /// ```
    public struct Grammar: Sendable {
        public var metas: [MetaProperty] = []
        public var rules: [Rule]

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)

            for meta in metas {
                try meta.accept(visitor)
            }
            for rule in rules {
                try rule.accept(visitor)
            }

            try visitor.didVisit(self)
        }

        public static func from(
            _ node: SwiftPEGGrammar.Grammar
        ) -> Self {
            .init(
                metas: node.metas.map(MetaProperty.from),
                rules: node.rules.map(Rule.from)
            )
        }
    }

    /// ```
    /// meta:
    ///     | "@" name=IDENT values=metaValue* ';'
    ///     ;
    /// ```
    public struct MetaProperty: Hashable, Sendable {
        public var name: String
        public var values: [Value] = []

        public init(name: String, values: [Value] = []) {
            self.name = name
            self.values = values
        }

        public init(name: String, value: Value) {
            self.name = name
            self.values = [value]
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)
            try visitor.didVisit(self)
        }

        public static func from(
            _ node: SwiftPEGGrammar.Meta
        ) -> Self {
            .init(
                name: String(node.name.string),
                values: node.values.map(Value.from)
            )
        }

        public enum Value: Hashable, Sendable {
            /// `IDENT`
            case identifier(String)

            /// `STRING`
            /// Note: Does not include quotes.
            case string(String)

            public static func from(
                _ node: SwiftPEGGrammar.MetaValue
            ) -> Self {
                switch node {
                case let value as SwiftPEGGrammar.MetaIdentifierValue:
                    return .identifier(String(value.identifier.string))

                case let value as SwiftPEGGrammar.MetaStringValue:
                    return .string(value.string.rawContents())

                default:
                    fatalError("Unknown meta-property value type \(type(of: node))")
                }
            }
        }
    }

    /// ```
    /// rule:
    ///     | ruleAttributes? ruleName ruleParameters? ":" action? failAction? '|'? alts ';'
    ///     ;
    /// ```
    public struct Rule: Hashable, Sendable {
        public var attributes: [RuleAttribute] = []
        public var name: String
        public var ruleParameters: [RuleParameter]?
        public var type: CommonAbstract.SwiftType?
        public var action: Action?
        public var failAction: Action?
        public var alts: [Alt]

        /// Whether this rule has been marked as reachable from a starting rule
        /// during grammar processing.
        public var isReachable: Bool = true

        /// Whether this rule is contained within a left-recursive chain.
        public var isLeftRecursive: Bool = false

        /// Whether this rule has been selected among its left-recursive chain
        /// to be memoized as a left-recursive lead.
        public var isLeftRecursiveLeader: Bool = false

        /// Returns `true` if `self` and `other` are equivalent in terms of the
        /// productions they reference, except for their name.
        func isEquivalent(to other: Self) -> Bool {
            var other = other
            other.name = self.name
            return self == other
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)

            for attribute in attributes {
                try attribute.accept(visitor)
            }

            if let ruleParameters {
                for ruleParameter in ruleParameters {
                    try ruleParameter.accept(visitor)
                }
            }

            for alt in alts {
                try alt.accept(visitor)
            }

            try visitor.didVisit(self)
        }

        /// Flattens rules that have a single alt in parenthesis.
        public func flattened() -> Self {
            var copy = self
            copy.alts = alts.compactMap({ $0.flattened() })

            guard alts.count == 1 && alts[0].namedItems.count == 1 else {
                return copy
            }

            switch alts[0].namedItems[0] {
            case .item(_, .atom(.group(let alts)), _):
                copy.alts = alts
            default:
                break
            }

            return copy
        }

        public static func from(
            _ node: SwiftPEGGrammar.Rule
        ) -> Self {
            return .init(
                attributes: node.attributes.map({ $0.attributes.map(RuleAttribute.from) }) ?? [],
                name: String(node.ruleName),
                ruleParameters: node.parameters.map({ $0.parameters.map(RuleParameter.from) }),
                type: node.name.type,
                action: node.action.map(Action.from),
                failAction: node.failAction.map(Action.from),
                alts: node.alts.map(Alt.from),
                isReachable: node.isReachable,
                isLeftRecursive: node.isLeftRecursive,
                isLeftRecursiveLeader: node.isLeftRecursiveLead
            )
        }
    }

    /// ```
    /// ruleParameter:
    ///     | identifier ':' swiftType
    ///     ;
    /// ```
    public struct RuleParameter: Hashable, CustomStringConvertible, Sendable {
        public var name: String
        public var type: CommonAbstract.SwiftType

        public var description: String {
            "\(name): \(type)"
        }

        public static func from(
            _ node: SwiftPEGGrammar.RuleParameter
        ) -> Self {
            .init(
                name: String(node.name.string),
                type: node.type
            )
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)
            try visitor.didVisit(self)
        }
    }

    /// `'@' identifier ('(' ','.ruleAttributeArguments+ ')")?`
    public struct RuleAttribute: Hashable, CustomStringConvertible, Sendable {
        public var name: String
        public var arguments: [RuleAttributeArgument]?

        public var description: String {
            if let arguments {
                return "@\(name)(\(arguments.map(\.description).joined(separator: ", ")))"
            } else {
                return "@\(name)"
            }
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)

            if let arguments {
                for argument in arguments {
                    try argument.accept(visitor)
                }
            }

            try visitor.didVisit(self)
        }

        public static func from(
            _ node: SwiftPEGGrammar.RuleAttribute
        ) -> Self {
            if let arguments = node.arguments?.arguments {
                return .init(
                    name: node.name.description,
                    arguments: arguments.map(RuleAttributeArgument.from)
                )
            } else {
                return .init(name: node.name.description)
            }
        }
    }

    /// `(identifier ':')? ruleAttributeValue`
    public enum RuleAttributeArgument: Hashable, CustomStringConvertible, Sendable {
        case labeled(String, RuleAttributeValue)
        case unlabeled(RuleAttributeValue)

        public var value: RuleAttributeValue {
            switch self {
            case .labeled(_, let value):
                return value

            case .unlabeled(let value):
                return value
            }
        }

        public var description: String {
            switch self {
            case .labeled(let label, let value):
                return "\(label): \(value)"

            case .unlabeled(let value):
                return value.description
            }
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)

            try value.accept(visitor)

            try visitor.didVisit(self)
        }

        public static func from(
            _ node: SwiftPEGGrammar.RuleAttributeArgument
        ) -> Self {
            if let label = node.label {
                return .labeled(label.description, .from(node.attributeValue))
            } else {
                return .unlabeled(.from(node.attributeValue))
            }
        }
    }

    /// ```
    /// ruleAttributeValue:
    ///     | string
    ///     | identifier
    ///     | integer
    ///     ;
    /// ```
    public enum RuleAttributeValue: Hashable, CustomStringConvertible, Sendable {
        /// `string`
        case string(String)
        /// `identifier`
        case identifier(String)
        /// `integer`
        case integer(Int)

        public var description: String {
            switch self {
            case .string(let value):
                return value.debugDescription

            case .identifier(let value):
                return value

            case .integer(let value):
                return value.description
            }
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)
            try visitor.didVisit(self)
        }

        public static func from(
            _ node: SwiftPEGGrammar.RuleAttributeValue
        ) -> Self {
            switch node.value {
            case .identifier(let ident):
                return .identifier(ident.description)

            case .string(let string):
                return .string(string.rawContents())

            case .integer(let value):
                return .integer(value)
            }
        }
    }

    /// `altLabel? namedItems action? failAction?`
    public struct Alt: Hashable, CustomStringConvertible, Sendable {
        public var label: String?
        public var namedItems: [NamedItem]
        public var action: Action? = nil
        public var failAction: Action? = nil

        @available(*, deprecated, renamed: "namedItems")
        public var items: [NamedItem] {
            namedItems
        }

        public var description: String {
            var string = ""
            if let label {
                string += "\(label): "
            }
            string += self.namedItems.map(\.description).joined(separator: " ")
            if let action {
                string += " \(action)"
            }
            if let failAction {
                string += " !!\(failAction)"
            }
            return string
        }

        /// Returns a copy of `self` with Cuts (`~`) removed.
        /// If this results in this production being empty, returns `nil`.
        var removingCuts: Self? {
            let namedItems = namedItems.compactMap(\.removingCuts)
            if namedItems.isEmpty { return nil }

            return .init(label: label, namedItems: namedItems, action: action, failAction: failAction)
        }

        /// Returns a copy of `self` with any optional productions elided.
        /// If this results in this production being empty, returns `nil`.
        var reduced: Self? {
            let namedItems = namedItems.compactMap(\.reduced)
            if namedItems.isEmpty { return nil }

            return .init(label: label, namedItems: namedItems, action: action, failAction: failAction)
        }

        /// Flattens this alt. Returns a copy of `self` with nested productions
        /// collapsed to the top-level whenever possible.
        ///
        /// If this results in this production being empty, returns `nil`.
        func flattened() -> Self? {
            let namedItems = namedItems.compactMap({ $0.flattened() })
            if namedItems.isEmpty && action == nil {
                return nil
            }

            var result: [NamedItem] = []
            for namedItem in namedItems {
                switch namedItem {
                case .item(nil, .atom(let atom), nil):
                    switch atom {
                    case .group(let alts) where alts.count == 1 && alts[0].label == nil && alts[0].action == nil && alts[0].failAction == nil:
                        result.append(contentsOf: alts[0].namedItems)

                    default:
                        result.append(namedItem)
                    }

                default:
                    result.append(namedItem)
                }
            }

            return .init(label: label, namedItems: result, action: action, failAction: failAction)
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)

            for namedItem in namedItems {
                try namedItem.accept(visitor)
            }

            try action?.accept(visitor)
            try failAction?.accept(visitor)

            try visitor.didVisit(self)
        }

        /// Returns `true` if both `self` and `other` execute equivalent productions,
        /// ignoring associated actions and labels.
        func isEquivalent(to other: Self) -> Bool {
            let selfCut = self.removingCuts
            let otherCut = other.removingCuts
            if selfCut == nil && otherCut == nil {
                return true
            }

            guard let selfCut, let otherCut else {
                return false
            }

            if selfCut.namedItems == otherCut.namedItems { return true }
            if selfCut.namedItems.count != otherCut.namedItems.count { return false }

            return selfCut.namedItems.elementsEqual(otherCut.namedItems, by: { $0.isEquivalent(to: $1) })
        }

        /// Returns `true` if `self` executes a subset of the production of
        /// `other`, such that `self == other + [extra productions in other]...`.
        /// `true` is also returned if `self` and `other` are equivalent.
        func isPrefix(of other: Self) -> Bool {
            let selfCut = self.removingCuts
            let otherCut = other.removingCuts
            if selfCut == nil && otherCut == nil {
                return true
            }
            guard let selfCut, let otherCut else {
                return false
            }

            if selfCut.namedItems == otherCut.namedItems { return true }
            // Prefixes require `self` to be at most the same size as `other`
            if selfCut.namedItems.count > otherCut.namedItems.count { return false }

            return selfCut.namedItems.elementsEqual(otherCut.namedItems[..<selfCut.namedItems.count], by: { $0.isEquivalent(to: $1) })
        }

        public static func from(
            _ node: SwiftPEGGrammar.Alt
        ) -> Self {
            .init(
                label: (node.altLabel?.name.string).map(String.init),
                namedItems: node.namedItems.map(NamedItem.from),
                action: node.action.map(Action.from),
                failAction: node.failAction.map(Action.from)
            )
        }
    }

    /// `actionAttribute* '{' balancedTokens '}'`
    public struct Action: Hashable, CustomStringConvertible, Sendable {
        public var attributes: [ActionAttribute]
        public var string: String

        public var description: String {
            if attributes.isEmpty {
                return "{\(string)}"
            } else {
                return "\(attributes.map(\.description).joined(separator: " ")) {\(string)}"
            }
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            for attribute in attributes {
                try attribute.accept(visitor)
            }
            try visitor.visit(self)
            try visitor.didVisit(self)
        }

        public static func from(
            _ node: SwiftPEGGrammar.Action
        ) -> Self {
            return .init(
                attributes: node.attributes.map(ActionAttribute.from),
                string: node.rawAction
            )
        }
    }

    public struct ActionAttribute: Hashable, CustomStringConvertible, Sendable {
        public var name: String

        public var description: String {
            return "@\(name)"
        }

        public static func from(
            _ node: SwiftPEGGrammar.ActionAttribute
        ) -> Self {
            return .init(
                name: String(node.name.string)
            )
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)
            try visitor.didVisit(self)
        }
    }

    /// ```
    /// namedItem:
    ///     | name=IDENT? item ('[' swiftType ']')?
    ///     | lookahead
    ///     ;
    /// ```
    @GenerateCaseChecks
    public enum NamedItem: Hashable, CustomStringConvertible, Sendable {
        /// `name=IDENT? item ('[' swiftType ']')?`
        case item(name: String? = nil, Item, type: CommonAbstract.SwiftType? = nil)
        /// ```
        /// lookahead:
        ///     | '&''&' ~ atom
        ///     | '&' ~ atom
        ///     | '!' ~ atom
        ///     | '~'
        ///     ;
        /// ```
        case lookahead(Lookahead)

        /// Gets the item associated with this named item, if it is an item,
        /// otherwise returns `nil`.
        var asItem: Item? {
            switch self {
            case .item(_, let item, _):
                return item
            case .lookahead:
                return nil
            }
        }

        /// Returns `true` if `self` is a lookahead of Cut (`~`) type.
        var isCut: Bool {
            switch self {
            case .lookahead(.cut): return true
            default: return false
            }
        }

        /// Returns a copy of `self` with Cuts (`~`) removed.
        /// If this results in this production being empty, returns `nil`.
        var removingCuts: Self? {
            switch self {
            case .item(let name, let item, let type):
                return item.removingCuts.map { Self.item(name: name, $0, type: type) }

            case .lookahead(let lookahead):
                return lookahead.removingCuts.map(Self.lookahead)
            }
        }

        /// Returns a copy of `self` with any optional productions elided.
        /// If this results in this production being empty, returns `nil`.
        var reduced: Self? {
            switch self {
            case .item(let name, let item, let type):
                return item.reduced.map { Self.item(name: name, $0, type: type) }

            case .lookahead(let lookahead):
                return lookahead.reduced.map(Self.lookahead)
            }
        }

        public var description: String {
            switch self {
            case .item(let name?, let item, let type?):
                return "\(name)=\(item)[\(type)]"
            case .item(let name?, let item, nil):
                return "\(name)=\(item)"
            case .item(nil, let item, let type?):
                return "\(item)[\(type)]"
            case .item(nil, let item, nil):
                return item.description
            case .lookahead(let lookahead):
                return lookahead.description
            }
        }

        /// Flattens this alt. Returns a copy of `self` with nested productions
        /// collapsed to the top-level whenever possible.
        ///
        /// If this results in this production being empty, returns `nil`.
        func flattened() -> Self? {
            switch self {
            case .item(let name, let item, let type):
                item.flattened().map { Self.item(name: name, $0, type: type) }

            case .lookahead(let lookahead):
                lookahead.flattened().map(Self.lookahead)
            }
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)

            switch self {
            case .item(_, let item, _):
                try item.accept(visitor)
            case .lookahead(let lookahead):
                try lookahead.accept(visitor)
            }

            try visitor.didVisit(self)
        }

        /// Returns `true` if both `self` and `other` execute equivalent productions,
        /// ignoring name and type.
        func isEquivalent(to other: Self) -> Bool {
            if self == other { return true }

            switch (self, other) {
            case (.item(_, let lhs, _), .item(_, let rhs, _)):
                return lhs.isEquivalent(to: rhs)

            case (.lookahead(let lhs), .lookahead(let rhs)):
                return lhs == rhs

            default:
                return false
            }
        }

        public static func from(
            _ node: SwiftPEGGrammar.NamedItem
        ) -> Self {
            if let item = node.item {
                let name = (node.name?.string).map(String.init)

                return .item(name: name, .from(item), type: node.type)
            } else {
                return .lookahead(.from(node.lookahead!))
            }
        }
    }

    /// ```
    /// item:
    ///     | '[' alts ']'
    ///     | atom '?'
    ///     | atom '*'
    ///     | atom '+'
    ///     | sep=atom '.' node=atom '+'
    ///     | atom
    ///     ;
    /// ```
    @GenerateCaseChecks
    public enum Item: Hashable, CustomStringConvertible, Sendable {
        /// `'[' alts ']'`
        case optionalItems([Alt])
        /// `atom '?'`
        case optional(Atom)
        /// `atom '*'`
        case zeroOrMore(Atom, repetitionMode: CommonAbstract.RepetitionMode = .standard)
        /// `atom '+'`
        case oneOrMore(Atom, repetitionMode: CommonAbstract.RepetitionMode = .standard)
        /// `sep=atom '.' node=atom '+'`
        case gather(sep: Atom, node: Atom, repetitionMode: CommonAbstract.RepetitionMode = .standard)
        /// `atom`
        case atom(Atom)

        public var description: String {
            switch self {
            case .atom(let atom):
                return atom.description

            case .gather(let sep, let node, let repetitionMode):
                return "\(sep).\(node)+\(repetitionMode._suffixString)"

            case .zeroOrMore(let atom, let repetitionMode):
                return "\(atom)*\(repetitionMode._suffixString)"

            case .oneOrMore(let atom, let repetitionMode):
                return "\(atom)+\(repetitionMode._suffixString)"

            case .optional(let atom):
                return "\(atom)?"

            case .optionalItems(let alts):
                return "[\(alts.map(\.description).joined(separator: " | "))]"
            }
        }

        /// If this Item is an atom or atom-related production, returns the
        /// associated value for the atom, otherwise returns `nil`.
        ///
        /// - note: For gather items, the atom returned is the `node` associated
        /// value.
        var atom: Atom? {
            switch self {
            case .atom(let atom):
                return atom

            case .gather(_, let node, _):
                return node

            case .zeroOrMore(let atom, _):
                return atom

            case .oneOrMore(let atom, _):
                return atom

            case .optional(let atom):
                return atom

            case .optionalItems:
                return nil
            }
        }

        /// Returns a copy of `self` with Cuts (`~`) removed.
        /// If this results in this production being empty, returns `nil`.
        var removingCuts: Self? {
            switch self {
            case .atom(let atom):
                return atom.removingCuts.map(Self.atom)

            case .gather(let sep, let node, let repetitionMode):
                if let sep = sep.removingCuts, let node = node.removingCuts {
                    return Self.gather(sep: sep, node: node, repetitionMode: repetitionMode)
                }
                return nil

            case .zeroOrMore(let atom, let repetitionMode):
                return atom.removingCuts.map {
                    Self.zeroOrMore($0, repetitionMode: repetitionMode)
                }

            case .oneOrMore(let atom, let repetitionMode):
                return atom.removingCuts.map {
                    Self.oneOrMore($0, repetitionMode: repetitionMode)
                }

            case .optional(let atom):
                return atom.removingCuts.map(Self.optional)

            case .optionalItems(let alts):
                let alts = alts.compactMap(\.removingCuts)
                if alts.isEmpty {
                    return nil
                }

                return .optionalItems(alts)
            }
        }

        /// Returns a copy of `self` with any optional productions elided.
        /// If this results in this production being empty, returns `nil`.
        var reduced: Self? {
            switch self {
            case .zeroOrMore, .optional, .optionalItems:
                return nil

            case .oneOrMore(let atom, let repetitionMode):
                return atom.reduced.map {
                    Self.oneOrMore($0, repetitionMode: repetitionMode)
                }

            case .gather(let sep, let node, let repetitionMode):
                switch (sep.reduced, node.reduced) {
                case (let sep?, let node?):
                    return Self.gather(sep: sep, node: node, repetitionMode: repetitionMode)

                case (nil, let node?):
                    // A gather with nil separators is equivalent to a 'node+'
                    // production
                    return Self.oneOrMore(node)

                case (_?, nil):
                    // A gather with nil nodes is equivalent to a 'sep*'
                    // production, which is nullable
                    return nil

                case (nil, nil):
                    return nil
                }

            case .atom(let atom):
                return atom.reduced.map(Self.atom)
            }
        }

        /// Flattens this alt. Returns a copy of `self` with nested productions
        /// collapsed to the top-level whenever possible.
        ///
        /// If this results in this production being empty, returns `nil`.
        func flattened() -> Self? {
            switch self {
            case .optional(let atom):
                return atom.flattened().map(Self.optional)

            case .optionalItems(let alts):
                let alts = alts.compactMap({ $0.flattened() })
                if alts.isEmpty { return nil }
                if alts.count == 1 { return .optional(.group(alts)) }

                return .optionalItems(alts)

            case .zeroOrMore(let atom, let repetitionMode):
                return atom.flattened().map({
                    Self.zeroOrMore($0, repetitionMode: repetitionMode)
                })

            case .oneOrMore(let atom, let repetitionMode):
                return atom.flattened().map({
                    Self.oneOrMore($0, repetitionMode: repetitionMode)
                })

            case .gather(let sep, let node, let repetitionMode):
                switch (sep.flattened(), node.flattened()) {
                case (let sep?, let node?):
                    return Self.gather(sep: sep, node: node, repetitionMode: repetitionMode)

                case (nil, let node?):
                    // A gather with just nodes is equivalent to a 'node+'
                    // production
                    return Self.oneOrMore(node, repetitionMode: repetitionMode)

                case (let sep?, nil):
                    // A gather with just separators is equivalent to a 'sep*'
                    // production
                    return Self.zeroOrMore(sep, repetitionMode: repetitionMode)

                case (nil, nil):
                    return nil
                }

            case .atom(let atom):
                return atom.flattened().map(Self.atom)
            }
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)

            switch self {
            case .atom(let atom):
                try atom.accept(visitor)

            case .gather(let sep, let node, _):
                try sep.accept(visitor)
                try node.accept(visitor)

            case .zeroOrMore(let atom, _):
                try atom.accept(visitor)

            case .oneOrMore(let atom, _):
                try atom.accept(visitor)

            case .optional(let atom):
                try atom.accept(visitor)

            case .optionalItems(let alts):
                for alt in alts {
                    try alt.accept(visitor)
                }
            }

            try visitor.didVisit(self)
        }

        /// Returns `true` if both `self` and `other` execute equivalent productions.
        func isEquivalent(to other: Self) -> Bool {
            if self == other { return true }

            switch (self, other) {
            // Check `[ atom ]` and `atom ?`
            case (.optionalItems(let alts), .atom(let rhs)) where alts.count == 1 && alts[0].namedItems.count == 1:
                return alts[0].namedItems[0].isEquivalent(
                    to: .item(name: nil, .atom(rhs), type: nil)
                )
            // Check `atom ?` and `[ atom ]`
            case (.atom(let lhs), .optionalItems(let alts)) where alts.count == 1 && alts[0].namedItems.count == 1:
                return alts[0].namedItems[0].isEquivalent(
                    to: .item(name: nil, .atom(lhs), type: nil)
                )
            default:
                return false
            }
        }

        public static func from(
            _ node: SwiftPEGGrammar.Item
        ) -> Self {
            switch node {
            case let item as SwiftPEGGrammar.OptionalItems:
                return .optionalItems(item.alts.map(Alt.from(_:)))

            case let item as SwiftPEGGrammar.OptionalItem:
                return .optional(Atom.from(item.atom))

            case let item as SwiftPEGGrammar.ZeroOrMoreItem:
                return .zeroOrMore(Atom.from(item.atom), repetitionMode: item.repetitionMode)

            case let item as SwiftPEGGrammar.OneOrMoreItem:
                return .oneOrMore(Atom.from(item.atom), repetitionMode: item.repetitionMode)

            case let item as SwiftPEGGrammar.GatherItem:
                return .gather(sep: Atom.from(item.sep), node: Atom.from(item.item), repetitionMode: item.repetitionMode)

            case let item as SwiftPEGGrammar.OptionalItem:
                return .optional(Atom.from(item.atom))

            case let item as SwiftPEGGrammar.AtomItem:
                return .atom(Atom.from(item.atom))

            default:
                fatalError("Unknown item type \(type(of: node))")
            }
        }
    }

    public indirect enum Lookahead: Hashable, CustomStringConvertible, Sendable {
        /// `'!' atom`
        case negative(Atom)
        /// `'&' atom`
        case positive(Atom)
        /// `'&''&' atom`
        case forced(Atom)
        /// `~`
        case cut

        public var description: String {
            switch self {
            case .negative(let atom):
                return "!\(atom)"

            case .positive(let atom):
                return "&\(atom)"

            case .forced(let atom):
                return "&&\(atom)"

            case .cut:
                return "~"
            }
        }

        /// Returns a copy of `self` with Cuts (`~`) removed.
        /// If this results in this production being empty, returns `nil`.
        var removingCuts: Self? {
            switch self {
            case .negative(let atom):
                return atom.removingCuts.map(Self.negative)

            case .positive(let atom):
                return atom.removingCuts.map(Self.positive)

            case .forced(let atom):
                return atom.removingCuts.map(Self.forced)

            case .cut:
                return nil
            }
        }

        /// Returns a copy of `self` with any optional productions elided.
        /// If this results in this production being empty, returns `nil`.
        var reduced: Self? {
            switch self {
            case .negative(let atom):
                return atom.reduced.map(Self.negative)

            case .positive(let atom):
                return atom.reduced.map(Self.positive)

            case .forced(let atom):
                return atom.reduced.map(Self.forced)

            case .cut:
                return nil
            }
        }

        /// Flattens this alt. Returns a copy of `self` with nested productions
        /// collapsed to the top-level whenever possible.
        ///
        /// If this results in this production being empty, returns `nil`.
        func flattened() -> Self? {
            switch self {
            case .negative(let atom):
                return atom.flattened().map(Self.negative)

            case .positive(let atom):
                return atom.flattened().map(Self.positive)

            case .forced(let atom):
                return atom.flattened().map(Self.forced)

            case .cut:
                return self
            }
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)

            switch self {
            case .forced(let atom):
                try atom.accept(visitor)

            case .positive(let atom):
                try atom.accept(visitor)

            case .negative(let atom):
                try atom.accept(visitor)

            default:
                break
            }

            try visitor.didVisit(self)
        }

        public static func from(
            _ node: SwiftPEGGrammar.LookaheadOrCut
        ) -> Self {
            switch node {
            case let forced as SwiftPEGGrammar.Forced:
                return .forced(Atom.from(forced.atom))

            case let positive as SwiftPEGGrammar.PositiveLookahead:
                return .positive(Atom.from(positive.atom))

            case let negative as SwiftPEGGrammar.NegativeLookahead:
                return .negative(Atom.from(negative.atom))

            case is SwiftPEGGrammar.Cut:
                return .cut

            default:
                fatalError("Unknown lookahead type \(type(of: node))")
            }
        }
    }

    /// ```
    /// atom:
    ///     | '(' alts ')'
    ///     | identifier atomParameters?
    ///     | string
    ///     ;
    /// ```
    public indirect enum Atom: Hashable, CustomStringConvertible, Sendable {
        /// `'(' alts ')'`
        @generateIsCase(accessLevel: "public")
        case group([Alt])

        /// `ident`
        case ruleName(String, parameters: [AtomParameter]? = nil)

        /// `IDENT`
        case token(String)

        /// `IDENT`, token has been defined before as the 'any token' construct.
        case anyToken(String)

        /// `STRING`
        case string(String, trimmed: String)

        /// Returns a copy of `self` with Cuts (`~`) removed.
        /// If this results in this production being empty, returns `nil`.
        var removingCuts: Self? {
            switch self {
            case .group(let alts):
                return .group(alts.compactMap(\.removingCuts))

            default:
                return self
            }
        }

        /// Returns a copy of `self` with any optional productions elided.
        /// If this results in this production being empty, returns `nil`.
        var reduced: Self? {
            switch self {
            case .group(let alts):
                let result = alts.compactMap(\.reduced)
                if result.isEmpty { return nil }
                return .group(result)

            default:
                return self
            }
        }

        public var description: String {
            switch self {
            case .group(let alts):
                return "(\(alts.map(\.description).joined(separator: " | ")))"

            case .ruleName(let ident, let parameters):
                if let parameters {
                    return "\(ident)(\(parameters.map(\.description).joined(separator: ",")))"
                }

                return ident

            case .token(let ident):
                return ident

            case .anyToken(let ident):
                return ident

            case .string(let str, _):
                return str
            }
        }

        /// Flattens this alt. Returns a copy of `self` with nested productions
        /// collapsed to the top-level whenever possible.
        ///
        /// If this results in this production being empty, returns `nil`.
        func flattened() -> Self? {
            switch self {
            case .group(let alts):
                let flattened = alts.compactMap({ $0.flattened() })
                if flattened.isEmpty { return nil }
                return .group(flattened)

            default:
                return self
            }
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)

            if case .group(let alts) = self {
                for alt in alts {
                    try alt.accept(visitor)
                }
            }
            if case .ruleName(_, let parameters?) = self {
                for parameter in parameters {
                    try parameter.accept(visitor)
                }
            }

            try visitor.didVisit(self)
        }

        public static func from(
            _ node: SwiftPEGGrammar.Atom
        ) -> Self {
            switch node {
            case let group as SwiftPEGGrammar.GroupAtom:
                return .group(group.alts.map(Alt.from(_:)))

            case let ident as SwiftPEGGrammar.IdentAtom:
                let value = ident.identifier.string

                switch ident.identity {
                case .ruleName:
                    let parameters = ident.parameters.map({ $0.parameters.map(AtomParameter.from) })

                    return .ruleName(String(value), parameters: parameters)

                case .token:
                    return .token(String(value))

                case .anyToken:
                    return .anyToken(String(value))

                case .unresolved:
                    return .ruleName(String(value))
                }

            case let string as SwiftPEGGrammar.StringAtom:
                return .string(string.string.asStringLiteral(), trimmed: string.string.rawContents())

            default:
                fatalError("Unknown atom type \(type(of: node))")
            }
        }
    }

    /// ```
    /// atomParameter:
    ///     | identifier ':' action
    ///     ;
    /// ```
    public struct AtomParameter: Hashable, CustomStringConvertible, Sendable {
        public var label: String
        public var action: Action

        public var description: String {
            "\(label): \(action)"
        }

        public static func from(
            _ node: SwiftPEGGrammar.AtomParameter
        ) -> Self {
            .init(
                label: String(node.label.string),
                action: .from(node.action)
            )
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)
            try visitor.didVisit(self)
        }
    }

    /// ```
    /// tokenDefinition:
    ///     | tokenOrFragmentSpecifier name=identifier '[' tokenCodeReference=STRING ']' ':' ~ tokenSyntax ';'
    ///     | tokenOrFragmentSpecifier name=identifier '[' tokenCodeReference=STRING ']' ';'
    ///     | tokenOrFragmentSpecifier name=identifier ':' ~ tokenSyntax ';'
    ///     | tokenOrFragmentSpecifier name=identifier ';'
    ///     ;
    ///
    /// tokenOrFragmentSpecifier:
    ///     | '$'
    ///     | '%'
    ///     ;
    /// ```
    public struct TokenDefinition: Equatable, CustomStringConvertible, Sendable {
        public var name: String

        /// Whether this token is a fragment, or a part of another token's syntax
        /// without being exposed to the parser as a token kind or lexed on its
        /// own in a token's lexing function.
        public var isFragment: Bool

        public var tokenCodeReference: String?

        /// The syntax definition of this token.
        public var tokenSyntax: CommonAbstract.TokenSyntax?

        /// The channel associated with this token, or `nil`, if it belongs to
        /// the default channel.
        public var tokenChannel: String? = nil

        /// String literal. Does not contains the quotes around the literal.
        /// May not be provided; in which case the literal is assumed to be the
        /// same value as `name` wrapped in any type of quotes.
        public var string: String? {
            guard let tokenSyntax else { return nil }
            guard let alt = tokenSyntax.alts.first, tokenSyntax.alts.count == 1 else {
                return nil
            }
            guard let item = alt.items.first, alt.items.count == 1 else {
                return nil
            }
            guard case .atom(let atom) = item else {
                return nil
            }
            guard atom.excluded.isEmpty else {
                return nil
            }
            guard case .literal(let literal) = atom.terminal else {
                return nil
            }

            return literal.contents
        }

        /// Returns the computed literal for this token.
        ///
        /// If `self.string` is non-nil, returns its value, otherwise returns
        /// `name`.
        ///
        /// Does not contains the quotes around the literal.
        public var computedLiteral: String {
            if let string {
                return string
            } else {
                return name
            }
        }

        public var description: String {
            let prefix = isFragment ? "%" : "$"

            switch (tokenCodeReference, tokenSyntax) {
            case (let tokenCodeReference?, let tokenSyntax?):
                return #"\#(prefix)\#(name)[\#(tokenCodeReference.debugDescription)]: \#(tokenSyntax) ;"#

            case (let tokenCodeReference?, nil):
                return #"\#(prefix)\#(name)[\#(tokenCodeReference.debugDescription)] ;"#

            case (nil, let tokenSyntax?):
                return #"\#(prefix)\#(name) : \#(tokenSyntax) ;"#

            case (nil, nil):
                return #"\#(prefix)\#(name) ;"#
            }
        }

        /// Accepts a given visitor, and recursively passes the visitor to nested
        /// property types within this object that can be visited, if present.
        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)
            try visitor.didVisit(self)
        }

        public static func from(
            _ node: SwiftPEGGrammar.TokenDefinition
        ) -> Self {
            .init(
                name: String(node.name.string),
                isFragment: node.isFragment,
                tokenCodeReference: node.tokenCodeReference.map({ $0.rawContents() }),
                tokenSyntax: node.tokenSyntax
            )
        }
    }

    /// ```
    /// tokenChannelDeclaration:
    ///     | '@' identifier name=identifier '~>' tokenChannelTarget ';'
    ///     | '@' identifier name=identifier? ';'
    ///     ;
    /// ```
    public struct TokenChannel: Equatable, CustomStringConvertible, Sendable {
        public var name: String?
        public var target: Target?

        public var description: String {
            guard let name else {
                return "@channel ;"
            }
            if let target {
                return "@channel \(name) ~> \(target) ;"
            }
            return "@channel \(name) ;"
        }

        public func accept<V: Visitor>(_ visitor: V) throws(V.VisitError) {
            try visitor.willVisit(self)
            try visitor.visit(self)
            try visitor.didVisit(self)
        }

        public static func from(
            _ node: SwiftPEGGrammar.TokenChannelDeclaration
        ) -> Self {
            .init(
                name: node.name.map(String.init),
                target: node.target.flatMap(Target.from)
            )
        }

        public enum Target: Equatable, CustomStringConvertible, Sendable {
            case skip
            case regular

            public var description: String {
                switch self {
                case .skip: "skip"
                case .regular: "regular"
                }
            }

            static func from(
                _ node: SwiftPEGGrammar.TokenChannelTarget
            ) -> Self? {
                switch node.identifier.string {
                case "skip":
                    return .skip

                case "regular":
                    return .regular

                default:
                    return nil
                }
            }
        }
    }

    /// Simplified visitor protocol for internal grammar trees.
    public protocol Visitor {
        associatedtype VisitError: Error = any Error

        func willVisit(_ node: TokenDefinition) throws(VisitError)
        func visit(_ node: TokenDefinition) throws(VisitError)
        func didVisit(_ node: TokenDefinition) throws(VisitError)

        func willVisit(_ node: TokenChannel) throws(VisitError)
        func visit(_ node: TokenChannel) throws(VisitError)
        func didVisit(_ node: TokenChannel) throws(VisitError)

        func willVisit(_ node: Grammar) throws(VisitError)
        func visit(_ node: Grammar) throws(VisitError)
        func didVisit(_ node: Grammar) throws(VisitError)

        func willVisit(_ node: MetaProperty) throws(VisitError)
        func visit(_ node: MetaProperty) throws(VisitError)
        func didVisit(_ node: MetaProperty) throws(VisitError)

        func willVisit(_ node: Rule) throws(VisitError)
        func visit(_ node: Rule) throws(VisitError)
        func didVisit(_ node: Rule) throws(VisitError)

        func willVisit(_ node: RuleParameter) throws(VisitError)
        func visit(_ node: RuleParameter) throws(VisitError)
        func didVisit(_ node: RuleParameter) throws(VisitError)

        func willVisit(_ node: RuleAttribute) throws(VisitError)
        func visit(_ node: RuleAttribute) throws(VisitError)
        func didVisit(_ node: RuleAttribute) throws(VisitError)

        func willVisit(_ node: RuleAttributeArgument) throws(VisitError)
        func visit(_ node: RuleAttributeArgument) throws(VisitError)
        func didVisit(_ node: RuleAttributeArgument) throws(VisitError)

        func willVisit(_ node: RuleAttributeValue) throws(VisitError)
        func visit(_ node: RuleAttributeValue) throws(VisitError)
        func didVisit(_ node: RuleAttributeValue) throws(VisitError)

        func willVisit(_ node: Alt) throws(VisitError)
        func visit(_ node: Alt) throws(VisitError)
        func didVisit(_ node: Alt) throws(VisitError)

        func willVisit(_ node: Action) throws(VisitError)
        func visit(_ node: Action) throws(VisitError)
        func didVisit(_ node: Action) throws(VisitError)

        func willVisit(_ node: NamedItem) throws(VisitError)
        func visit(_ node: NamedItem) throws(VisitError)
        func didVisit(_ node: NamedItem) throws(VisitError)

        func willVisit(_ node: Item) throws(VisitError)
        func visit(_ node: Item) throws(VisitError)
        func didVisit(_ node: Item) throws(VisitError)

        func willVisit(_ node: Lookahead) throws(VisitError)
        func visit(_ node: Lookahead) throws(VisitError)
        func didVisit(_ node: Lookahead) throws(VisitError)

        func willVisit(_ node: Atom) throws(VisitError)
        func visit(_ node: Atom) throws(VisitError)
        func didVisit(_ node: Atom) throws(VisitError)

        func willVisit(_ node: AtomParameter) throws(VisitError)
        func visit(_ node: AtomParameter) throws(VisitError)
        func didVisit(_ node: AtomParameter) throws(VisitError)
    }
}

public extension InternalGrammar.Visitor {
    func willVisit(_ node: InternalGrammar.Grammar) throws(VisitError) { }
    func visit(_ node: InternalGrammar.Grammar) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.Grammar) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.MetaProperty) throws(VisitError) { }
    func visit(_ node: InternalGrammar.MetaProperty) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.MetaProperty) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.Rule) throws(VisitError) { }
    func visit(_ node: InternalGrammar.Rule) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.Rule) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.RuleParameter) throws(VisitError) { }
    func visit(_ node: InternalGrammar.RuleParameter) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.RuleParameter) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.RuleAttribute) throws(VisitError) { }
    func visit(_ node: InternalGrammar.RuleAttribute) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.RuleAttribute) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.RuleAttributeArgument) throws(VisitError) { }
    func visit(_ node: InternalGrammar.RuleAttributeArgument) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.RuleAttributeArgument) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.RuleAttributeValue) throws(VisitError) { }
    func visit(_ node: InternalGrammar.RuleAttributeValue) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.RuleAttributeValue) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.Alt) throws(VisitError) { }
    func visit(_ node: InternalGrammar.Alt) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.Alt) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.Action) throws(VisitError) { }
    func visit(_ node: InternalGrammar.Action) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.Action) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.ActionAttribute) throws(VisitError) { }
    func visit(_ node: InternalGrammar.ActionAttribute) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.ActionAttribute) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.NamedItem) throws(VisitError) { }
    func visit(_ node: InternalGrammar.NamedItem) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.NamedItem) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.Item) throws(VisitError) { }
    func visit(_ node: InternalGrammar.Item) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.Item) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.Lookahead) throws(VisitError) { }
    func visit(_ node: InternalGrammar.Lookahead) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.Lookahead) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.Atom) throws(VisitError) { }
    func visit(_ node: InternalGrammar.Atom) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.Atom) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.AtomParameter) throws(VisitError) { }
    func visit(_ node: InternalGrammar.AtomParameter) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.AtomParameter) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.TokenDefinition) throws(VisitError) { }
    func visit(_ node: InternalGrammar.TokenDefinition) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.TokenDefinition) throws(VisitError) { }

    func willVisit(_ node: InternalGrammar.TokenChannel) throws(VisitError) { }
    func visit(_ node: InternalGrammar.TokenChannel) throws(VisitError) { }
    func didVisit(_ node: InternalGrammar.TokenChannel) throws(VisitError) { }
}
