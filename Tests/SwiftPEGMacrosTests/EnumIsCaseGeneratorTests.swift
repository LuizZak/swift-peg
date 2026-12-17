import Testing
import SwiftSyntaxMacros
import SwiftSyntaxMacrosTestSupport

@testable import SwiftPEGMacros

struct EnumIsCaseGeneratorTests {
    let testMacros: [String: Macro.Type] = [
        "GenerateIsCase": EnumIsCaseGenerator.self,
    ]

    @Test
    func macro_emptyEnum() {
        assertMacroExpansion("""
            @GenerateIsCase
            enum AnEnum {
            }
            """,
            expandedSource: #"""
            enum AnEnum {
            }
            """#,
            macros: testMacros)
    }

    @Test
    func macro_member() {
        assertMacroExpansion("""
            @GenerateIsCase
            enum AnEnum {
                case foo(Int)
                case b
                case bar(String, Double)
                case fezBez
            }
            """,
            expandedSource: #"""
            enum AnEnum {
                case foo(Int)
                case b
                case bar(String, Double)
                case fezBez

                var isFoo: Bool {
                    switch self {
                    case .foo:
                        return true
                    default:
                        return false
                    }
                }

                var isB: Bool {
                    switch self {
                    case .b:
                        return true
                    default:
                        return false
                    }
                }

                var isBar: Bool {
                    switch self {
                    case .bar:
                        return true
                    default:
                        return false
                    }
                }

                var isFezBez: Bool {
                    switch self {
                    case .fezBez:
                        return true
                    default:
                        return false
                    }
                }
            }
            """#,
            macros: testMacros)
    }

    @Test
    func macro_peer() {
        assertMacroExpansion("""
            enum AnEnum {
                case foo(Int)
                @GenerateIsCase
                case b
                @GenerateIsCase
                case bar(String, Double)
                case fezBez
            }
            """,
            expandedSource: #"""
            enum AnEnum {
                case foo(Int)
                case b

                var isB: Bool {
                    switch self {
                    case .b:
                        return true
                    default:
                        return false
                    }
                }
                case bar(String, Double)

                var isBar: Bool {
                    switch self {
                    case .bar:
                        return true
                    default:
                        return false
                    }
                }
                case fezBez
            }
            """#,
            macros: testMacros)
    }

    @Test
    func macro_respectsAccessLevelParameter() {
        assertMacroExpansion("""
            @GenerateIsCase(accessLevel: "private")
            enum AnEnum {
                case foo(Int)
                case bar(String, Double)
            }
            """,
            expandedSource: #"""
            enum AnEnum {
                case foo(Int)
                case bar(String, Double)

                private var isFoo: Bool {
                    switch self {
                    case .foo:
                        return true
                    default:
                        return false
                    }
                }

                private var isBar: Bool {
                    switch self {
                    case .bar:
                        return true
                    default:
                        return false
                    }
                }
            }
            """#,
            macros: testMacros)
    }
}
