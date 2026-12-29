import Testing
import SwiftSyntaxMacros
import SwiftSyntaxMacrosTestSupport

@testable import SwiftPEGMacros

struct NodeTypeMacroTests {
    let testMacros: [String: Macro.Type] = [
        "NodeType": NodeTypeMacro.self,
    ]

    @Test
    func nodeTypeMacro_noNodeMembers() {
        assertMacroExpansion("""
            @NodeType<BaseNode>
            class Node: BaseNode {
                private var _notANode: SomeOtherClass
            }
            """,
            expandedSource: #"""
            class Node: BaseNode {
                private var _notANode: SomeOtherClass

                /// Synthesized with `NodeTypeMacro`.
                override func forEachChild<E>(_ closure: (Node) throws(E) -> Void) throws(E) {

                }

                /// Synthesized with `NodeTypeMacro`.
                func deepCopy() -> Node {
                    return Node()
                }
            }
            """#,
            macros: testMacros)
    }

    @Test
    func nodeTypeMacro_simpleType() {
        assertMacroExpansion("""
            @NodeType<BaseNode>
            class Node: BaseNode {
                @NodeProperty
                private var _subNode1: SubNode
                @NodeProperty
                private var _subNode2: OtherSubNode

                private var _notANode: SomeOtherClass
            }
            """,
            expandedSource: #"""
            class Node: BaseNode {
                @NodeProperty
                private var _subNode1: SubNode
                @NodeProperty
                private var _subNode2: OtherSubNode

                private var _notANode: SomeOtherClass

                /// Synthesized with `NodeTypeMacro`.
                var subNode1: SubNode {
                    get {
                        _subNode1
                    }
                    set {
                        _subNode1.parent = nil
                        _subNode1 = newValue
                        _subNode1.parent = self
                    }
                }

                /// Synthesized with `NodeTypeMacro`.
                var subNode2: OtherSubNode {
                    get {
                        _subNode2
                    }
                    set {
                        _subNode2.parent = nil
                        _subNode2 = newValue
                        _subNode2.parent = self
                    }
                }

                /// Synthesized with `NodeTypeMacro`.
                init(subNode1: SubNode, subNode2: OtherSubNode) {
                    self._subNode1 = subNode1
                    self._subNode2 = subNode2

                    super.init()

                    self._subNode1.parent = self
                    self._subNode2.parent = self
                }

                /// Synthesized with `NodeTypeMacro`.
                override func forEachChild<E>(_ closure: (Node) throws(E) -> Void) throws(E) {
                    try subNode1.forEachNode(closure)
                    try subNode2.forEachNode(closure)
                }

                /// Synthesized with `NodeTypeMacro`.
                func deepCopy() -> Node {
                    return Node(subNode1: subNode1.deepCopy(), subNode2: subNode2.deepCopy())
                }
            }
            """#,
            macros: testMacros)
    }

    @Test
    func nodeTypeMacro_arrayType() {
        assertMacroExpansion("""
            @NodeType<BaseNode>
            class Node: BaseNode {
                @NodeProperty
                private var _nodes: [SubNode]
            }
            """,
            expandedSource: #"""
            class Node: BaseNode {
                @NodeProperty
                private var _nodes: [SubNode]

                /// Synthesized with `NodeTypeMacro`.
                var nodes: [SubNode] {
                    get {
                        _nodes
                    }
                    set {
                        _nodes.forEach({
                            $0.parent = nil
                        })
                        _nodes = newValue
                        _nodes.forEach({
                            $0.parent = self
                        })
                    }
                }

                /// Synthesized with `NodeTypeMacro`.
                init(nodes: [SubNode]) {
                    self._nodes = nodes

                    super.init()

                    self._nodes.forEach({
                        $0.parent = self
                    })
                }

                /// Synthesized with `NodeTypeMacro`.
                override func forEachChild<E>(_ closure: (Node) throws(E) -> Void) throws(E) {
                    try nodes.forEachNode(closure)
                }

                /// Synthesized with `NodeTypeMacro`.
                func deepCopy() -> Node {
                    return Node(nodes: nodes.map({
                    $0.deepCopy()
                            }))
                }
            }
            """#,
            macros: testMacros)
    }

    @Test
    func nodeTypeMacro_optionalType() {
        assertMacroExpansion("""
            @NodeType<BaseNode>
            class Node: BaseNode {
                @NodeProperty
                private var _maybeNode: SubNode?
            }
            """,
            expandedSource: #"""
            class Node: BaseNode {
                @NodeProperty
                private var _maybeNode: SubNode?

                /// Synthesized with `NodeTypeMacro`.
                var maybeNode: SubNode? {
                    get {
                        _maybeNode
                    }
                    set {
                        _maybeNode?.parent = nil
                        _maybeNode = newValue
                        _maybeNode?.parent = self
                    }
                }

                /// Synthesized with `NodeTypeMacro`.
                init(maybeNode: SubNode?) {
                    self._maybeNode = maybeNode

                    super.init()

                    self._maybeNode?.parent = self
                }

                /// Synthesized with `NodeTypeMacro`.
                override func forEachChild<E>(_ closure: (Node) throws(E) -> Void) throws(E) {
                    try maybeNode.forEachNode(closure)
                }

                /// Synthesized with `NodeTypeMacro`.
                func deepCopy() -> Node {
                    return Node(maybeNode: maybeNode?.deepCopy())
                }
            }
            """#,
            macros: testMacros)
    }

    @Test
    func nodeTypeMacro_optionalArrayType() {
        assertMacroExpansion("""
            @NodeType<BaseNode>
            class Node: BaseNode {
                @NodeProperty
                private var _maybeArrayNode: [SubNode]?
            }
            """,
            expandedSource: #"""
            class Node: BaseNode {
                @NodeProperty
                private var _maybeArrayNode: [SubNode]?

                /// Synthesized with `NodeTypeMacro`.
                var maybeArrayNode: [SubNode]? {
                    get {
                        _maybeArrayNode
                    }
                    set {
                        _maybeArrayNode?.forEach({
                            $0.parent = nil
                        })
                        _maybeArrayNode = newValue
                        _maybeArrayNode?.forEach({
                            $0.parent = self
                        })
                    }
                }

                /// Synthesized with `NodeTypeMacro`.
                init(maybeArrayNode: [SubNode]?) {
                    self._maybeArrayNode = maybeArrayNode

                    super.init()

                    self._maybeArrayNode?.forEach({
                        $0.parent = self
                    })
                }

                /// Synthesized with `NodeTypeMacro`.
                override func forEachChild<E>(_ closure: (Node) throws(E) -> Void) throws(E) {
                    try maybeArrayNode.forEachNode(closure)
                }

                /// Synthesized with `NodeTypeMacro`.
                func deepCopy() -> Node {
                    return Node(maybeArrayNode: maybeArrayNode?.map({
                    $0.deepCopy()
                            }))
                }
            }
            """#,
            macros: testMacros)
    }

    @Test
    func nodeTypeMacro_mixed_simpleType_arrayType() {
        assertMacroExpansion("""
            @NodeType<BaseNode>
            class Node: BaseNode {
                @NodeProperty
                private var _nodes: [SubNode]
                @NodeProperty
                private var _subNode2: OtherSubNode
            }
            """,
            expandedSource: #"""
            class Node: BaseNode {
                @NodeProperty
                private var _nodes: [SubNode]
                @NodeProperty
                private var _subNode2: OtherSubNode

                /// Synthesized with `NodeTypeMacro`.
                var nodes: [SubNode] {
                    get {
                        _nodes
                    }
                    set {
                        _nodes.forEach({
                            $0.parent = nil
                        })
                        _nodes = newValue
                        _nodes.forEach({
                            $0.parent = self
                        })
                    }
                }

                /// Synthesized with `NodeTypeMacro`.
                var subNode2: OtherSubNode {
                    get {
                        _subNode2
                    }
                    set {
                        _subNode2.parent = nil
                        _subNode2 = newValue
                        _subNode2.parent = self
                    }
                }

                /// Synthesized with `NodeTypeMacro`.
                init(nodes: [SubNode], subNode2: OtherSubNode) {
                    self._nodes = nodes
                    self._subNode2 = subNode2

                    super.init()

                    self._nodes.forEach({
                        $0.parent = self
                    })
                    self._subNode2.parent = self
                }

                /// Synthesized with `NodeTypeMacro`.
                override func forEachChild<E>(_ closure: (Node) throws(E) -> Void) throws(E) {
                    try nodes.forEachNode(closure)
                    try subNode2.forEachNode(closure)
                }

                /// Synthesized with `NodeTypeMacro`.
                func deepCopy() -> Node {
                    return Node(nodes: nodes.map({
                    $0.deepCopy()
                            }), subNode2: subNode2.deepCopy())
                }
            }
            """#,
            macros: testMacros)
    }

    @Test
    func nodeTypeMacro_copiesComments() {
        assertMacroExpansion("""
            @NodeType<BaseNode>
            class Node: BaseNode {
                /// First subnode
                @NodeProperty
                private var _subNode1: SubNode
                /// Second subnode
                @NodeProperty
                private var _subNode2: OtherSubNode

                private var _notANode: SomeOtherClass
            }
            """,
            expandedSource: #"""
            class Node: BaseNode {
                /// First subnode
                @NodeProperty
                private var _subNode1: SubNode
                /// Second subnode
                @NodeProperty
                private var _subNode2: OtherSubNode

                private var _notANode: SomeOtherClass

                /// First subnode
                /// Synthesized with `NodeTypeMacro`.
                var subNode1: SubNode {
                    get {
                        _subNode1
                    }
                    set {
                        _subNode1.parent = nil
                        _subNode1 = newValue
                        _subNode1.parent = self
                    }
                }

                /// Second subnode
                /// Synthesized with `NodeTypeMacro`.
                var subNode2: OtherSubNode {
                    get {
                        _subNode2
                    }
                    set {
                        _subNode2.parent = nil
                        _subNode2 = newValue
                        _subNode2.parent = self
                    }
                }

                /// Synthesized with `NodeTypeMacro`.
                init(subNode1: SubNode, subNode2: OtherSubNode) {
                    self._subNode1 = subNode1
                    self._subNode2 = subNode2

                    super.init()

                    self._subNode1.parent = self
                    self._subNode2.parent = self
                }

                /// Synthesized with `NodeTypeMacro`.
                override func forEachChild<E>(_ closure: (Node) throws(E) -> Void) throws(E) {
                    try subNode1.forEachNode(closure)
                    try subNode2.forEachNode(closure)
                }

                /// Synthesized with `NodeTypeMacro`.
                func deepCopy() -> Node {
                    return Node(subNode1: subNode1.deepCopy(), subNode2: subNode2.deepCopy())
                }
            }
            """#,
            macros: testMacros)
    }

    @Test
    func nodeTypeMacro_copiesInitializer() {
        assertMacroExpansion("""
            @NodeType<BaseNode>
            class Node: BaseNode {
                /// First subnode
                @NodeProperty
                private var _subNode: SubNode? = nil
            }
            """,
            expandedSource: #"""
            class Node: BaseNode {
                /// First subnode
                @NodeProperty
                private var _subNode: SubNode? = nil

                /// First subnode
                /// Synthesized with `NodeTypeMacro`.
                var subNode: SubNode? {
                    get {
                        _subNode
                    }
                    set {
                        _subNode?.parent = nil
                        _subNode = newValue
                        _subNode?.parent = self
                    }
                }

                /// Synthesized with `NodeTypeMacro`.
                init(subNode: SubNode? = nil) {
                    self._subNode = subNode

                    super.init()

                    self._subNode?.parent = self
                }

                /// Synthesized with `NodeTypeMacro`.
                override func forEachChild<E>(_ closure: (Node) throws(E) -> Void) throws(E) {
                    try subNode.forEachNode(closure)
                }

                /// Synthesized with `NodeTypeMacro`.
                func deepCopy() -> Node {
                    return Node(subNode: subNode?.deepCopy())
                }
            }
            """#,
            macros: testMacros)
    }

    @Test
    func nodeTypeMacro_inheritsAccessLevelFromClass() {
        assertMacroExpansion("""
            @NodeType<BaseNode>
            open class Node: BaseNode {
                /// First subnode
                @NodeProperty
                private var _subNode1: SubNode
                /// Second subnode
                @NodeProperty
                private var _subNode2: OtherSubNode

                private var _notANode: SomeOtherClass
            }
            """,
            expandedSource: #"""
            open class Node: BaseNode {
                /// First subnode
                @NodeProperty
                private var _subNode1: SubNode
                /// Second subnode
                @NodeProperty
                private var _subNode2: OtherSubNode

                private var _notANode: SomeOtherClass

                /// First subnode
                /// Synthesized with `NodeTypeMacro`.
                open var subNode1: SubNode {
                    get {
                        _subNode1
                    }
                    set {
                        _subNode1.parent = nil
                        _subNode1 = newValue
                        _subNode1.parent = self
                    }
                }

                /// Second subnode
                /// Synthesized with `NodeTypeMacro`.
                open var subNode2: OtherSubNode {
                    get {
                        _subNode2
                    }
                    set {
                        _subNode2.parent = nil
                        _subNode2 = newValue
                        _subNode2.parent = self
                    }
                }

                /// Synthesized with `NodeTypeMacro`.
                public init(subNode1: SubNode, subNode2: OtherSubNode) {
                    self._subNode1 = subNode1
                    self._subNode2 = subNode2

                    super.init()

                    self._subNode1.parent = self
                    self._subNode2.parent = self
                }

                /// Synthesized with `NodeTypeMacro`.
                open override func forEachChild<E>(_ closure: (Node) throws(E) -> Void) throws(E) {
                    try subNode1.forEachNode(closure)
                    try subNode2.forEachNode(closure)
                }

                /// Synthesized with `NodeTypeMacro`.
                public func deepCopy() -> Node {
                    return Node(subNode1: subNode1.deepCopy(), subNode2: subNode2.deepCopy())
                }
            }
            """#,
            macros: testMacros)
    }

    @Test
    func nodeTypeMacro_nodeRequiredAttribute_noNodeProperties() {
        assertMacroExpansion("""
            @NodeType<BaseNode>
            class Node: BaseNode {
                @NodeRequired
                public private(set) var notANode: SomeOtherClass
            }
            """,
            expandedSource: #"""
            class Node: BaseNode {
                @NodeRequired
                public private(set) var notANode: SomeOtherClass

                /// Synthesized with `NodeTypeMacro`.
                init(notANode: SomeOtherClass) {
                    self.notANode = notANode

                    super.init()
                }

                /// Synthesized with `NodeTypeMacro`.
                override func forEachChild<E>(_ closure: (Node) throws(E) -> Void) throws(E) {

                }

                /// Synthesized with `NodeTypeMacro`.
                func deepCopy() -> Node {
                    return Node(notANode: notANode)
                }
            }
            """#,
            macros: testMacros)
    }

    @Test
    func nodeTypeMacro_nodeRequiredAttribute_withNodeProperties() {
        assertMacroExpansion("""
            @NodeType<BaseNode>
            class Node: BaseNode {
                @NodeProperty
                private var _subNode1: SubNode

                @NodeRequired
                public private(set) var notANode: SomeOtherClass
            }
            """,
            expandedSource: #"""
            class Node: BaseNode {
                @NodeProperty
                private var _subNode1: SubNode

                @NodeRequired
                public private(set) var notANode: SomeOtherClass

                /// Synthesized with `NodeTypeMacro`.
                var subNode1: SubNode {
                    get {
                        _subNode1
                    }
                    set {
                        _subNode1.parent = nil
                        _subNode1 = newValue
                        _subNode1.parent = self
                    }
                }

                /// Synthesized with `NodeTypeMacro`.
                init(subNode1: SubNode, notANode: SomeOtherClass) {
                    self._subNode1 = subNode1
                    self.notANode = notANode

                    super.init()

                    self._subNode1.parent = self
                }

                /// Synthesized with `NodeTypeMacro`.
                override func forEachChild<E>(_ closure: (Node) throws(E) -> Void) throws(E) {
                    try subNode1.forEachNode(closure)
                }

                /// Synthesized with `NodeTypeMacro`.
                func deepCopy() -> Node {
                    return Node(subNode1: subNode1.deepCopy(), notANode: notANode)
                }
            }
            """#,
            macros: testMacros)
    }

    @Test
    func nodeTypeMacro_nodeRequiredAttribute_withNodeProperties_respectsDeclarationOrderOnInitializer() {
        assertMacroExpansion("""
            @NodeType<BaseNode>
            class Node: BaseNode {
                @NodeProperty
                private var _subNode1: SubNode

                @NodeRequired
                public private(set) var notANode: SomeOtherClass

                @NodeProperty
                private var _subNode2: OtherSubNode
            }
            """,
            expandedSource: #"""
            class Node: BaseNode {
                @NodeProperty
                private var _subNode1: SubNode

                @NodeRequired
                public private(set) var notANode: SomeOtherClass

                @NodeProperty
                private var _subNode2: OtherSubNode

                /// Synthesized with `NodeTypeMacro`.
                var subNode1: SubNode {
                    get {
                        _subNode1
                    }
                    set {
                        _subNode1.parent = nil
                        _subNode1 = newValue
                        _subNode1.parent = self
                    }
                }

                /// Synthesized with `NodeTypeMacro`.
                var subNode2: OtherSubNode {
                    get {
                        _subNode2
                    }
                    set {
                        _subNode2.parent = nil
                        _subNode2 = newValue
                        _subNode2.parent = self
                    }
                }

                /// Synthesized with `NodeTypeMacro`.
                init(subNode1: SubNode, notANode: SomeOtherClass, subNode2: OtherSubNode) {
                    self._subNode1 = subNode1
                    self._subNode2 = subNode2
                    self.notANode = notANode

                    super.init()

                    self._subNode1.parent = self
                    self._subNode2.parent = self
                }

                /// Synthesized with `NodeTypeMacro`.
                override func forEachChild<E>(_ closure: (Node) throws(E) -> Void) throws(E) {
                    try subNode1.forEachNode(closure)
                    try subNode2.forEachNode(closure)
                }

                /// Synthesized with `NodeTypeMacro`.
                func deepCopy() -> Node {
                    return Node(subNode1: subNode1.deepCopy(), notANode: notANode, subNode2: subNode2.deepCopy())
                }
            }
            """#,
            macros: testMacros)
    }

    @Test
    func nodeTypeMacro_nodeRequiredAttribute_usesInitialValueInInitializerArgument() {
        assertMacroExpansion("""
            @NodeType<BaseNode>
            class Node: BaseNode {
                @NodeRequired
                public var notANode: Int = 0
            }
            """,
            expandedSource: #"""
            class Node: BaseNode {
                @NodeRequired
                public var notANode: Int = 0

                /// Synthesized with `NodeTypeMacro`.
                init(notANode: Int = 0) {
                    self.notANode = notANode

                    super.init()
                }

                /// Synthesized with `NodeTypeMacro`.
                override func forEachChild<E>(_ closure: (Node) throws(E) -> Void) throws(E) {

                }

                /// Synthesized with `NodeTypeMacro`.
                func deepCopy() -> Node {
                    return Node(notANode: notANode)
                }
            }
            """#,
            macros: testMacros)
    }
}
