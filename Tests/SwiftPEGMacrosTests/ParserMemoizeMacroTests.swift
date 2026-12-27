import Testing
import SwiftSyntaxMacros
import SwiftSyntaxMacrosTestSupport

@testable import SwiftPEGMacros

struct ParserMemoizeMacroTests {
    let testMacros: [String: Macro.Type] = [
        "memoized": ParserMemoizeMacro.self,
    ]

    @Test
    func memoizeMacro_copiesAccessLevel() {
        assertMacroExpansion("""
            @memoized("method")
            public func __method__() -> Any {
                return 0
            }
            """,
            expandedSource: """
            public func __method__() -> Any {
                return 0
            }

            /// Memoized version of `__method__`.
            public func method() -> Any {
                let key = makeKey("method", arguments: nil)
                if let cached: CacheEntry = self.cache[key] {
                    self.restore(cached.mark)
                    return cached.realize()
                }
                let result: Any = __method__()
                let mark = self.mark()
                let priorReach = self.resetReach(mark)
                self.cache[key] = CacheEntry(mark: mark, reach: self.reach, result: result)
                let reach = self.resetReach(priorReach)
                self.updateReach(reach)

                return result
            }
            """,
            macros: testMacros)
    }

    @Test
    func memoizeMacro_copiesGenericParametersAndWhere() {
        assertMacroExpansion("""
            @memoized("method")
            public func __method__<T>() -> T? where T: U {
                return 0
            }
            """,
            expandedSource: """
            public func __method__<T>() -> T? where T: U {
                return 0
            }

            /// Memoized version of `__method__`.
            public func method<T>() -> T? where T: U {
                let key = makeKey("method", arguments: nil)
                if let cached: CacheEntry = self.cache[key] {
                    self.restore(cached.mark)
                    return cached.realize()
                }
                let result: T? = __method__()
                let mark = self.mark()
                let priorReach = self.resetReach(mark)
                self.cache[key] = CacheEntry(mark: mark, reach: self.reach, result: result)
                let reach = self.resetReach(priorReach)
                self.updateReach(reach)

                return result
            }
            """,
            macros: testMacros)
    }

    @Test
    func memoizeMacro_customCacheTarget() {
        assertMacroExpansion("""
            @memoized("method", "other.cache[0]")
            func __method__() -> Any {
                return 0
            }
            """,
            expandedSource: """
            func __method__() -> Any {
                return 0
            }

            /// Memoized version of `__method__`.
            func method() -> Any {
                let key = makeKey("method", arguments: nil)
                if let cached: CacheEntry = other.cache[0] [key] {
                    self.restore(cached.mark)
                    return cached.realize()
                }
                let result: Any = __method__()
                let mark = self.mark()
                let priorReach = self.resetReach(mark)
                other.cache[0] [key] = CacheEntry(mark: mark, reach: self.reach, result: result)
                let reach = self.resetReach(priorReach)
                self.updateReach(reach)

                return result
            }
            """,
            macros: testMacros)
    }

    @Test
    func memoizeMacro_asyncMethod() {
        assertMacroExpansion("""
            @memoized("method")
            func m() async -> Any {
                return 0
            }
            """,
            expandedSource: """
            func m() async -> Any {
                return 0
            }

            /// Memoized version of `m`.
            func method() async -> Any {
                let key = makeKey("method", arguments: nil)
                if let cached: CacheEntry = self.cache[key] {
                    self.restore(cached.mark)
                    return cached.realize()
                }
                let result: Any = await m()
                let mark = self.mark()
                let priorReach = self.resetReach(mark)
                self.cache[key] = CacheEntry(mark: mark, reach: self.reach, result: result)
                let reach = self.resetReach(priorReach)
                self.updateReach(reach)

                return result
            }
            """,
            macros: testMacros)
    }

    @Test
    func memoizeMacro_asyncThrowingMethod_tryPrecedesAwait() {
        assertMacroExpansion("""
            @memoized("method")
            func m() async throws -> Any {
                return 0
            }
            """,
            expandedSource: """
            func m() async throws -> Any {
                return 0
            }

            /// Memoized version of `m`.
            func method() async throws -> Any {
                let key = makeKey("method", arguments: nil)
                if let cached: CacheEntry = self.cache[key] {
                    self.restore(cached.mark)
                    return cached.realize()
                }
                let result: Any = try await m()
                let mark = self.mark()
                let priorReach = self.resetReach(mark)
                self.cache[key] = CacheEntry(mark: mark, reach: self.reach, result: result)
                let reach = self.resetReach(priorReach)
                self.updateReach(reach)

                return result
            }
            """,
            macros: testMacros)
    }

    @Test
    func memoizeMacro_nonThrowing() {
        assertMacroExpansion("""
            @memoized("method")
            func __method__() -> Any {
                return 0
            }
            """,
            expandedSource: """
            func __method__() -> Any {
                return 0
            }

            /// Memoized version of `__method__`.
            func method() -> Any {
                let key = makeKey("method", arguments: nil)
                if let cached: CacheEntry = self.cache[key] {
                    self.restore(cached.mark)
                    return cached.realize()
                }
                let result: Any = __method__()
                let mark = self.mark()
                let priorReach = self.resetReach(mark)
                self.cache[key] = CacheEntry(mark: mark, reach: self.reach, result: result)
                let reach = self.resetReach(priorReach)
                self.updateReach(reach)

                return result
            }
            """,
            macros: testMacros)
    }

    @Test
    func memoizeMacro_noArguments() {
        assertMacroExpansion("""
            @memoized("method")
            func __method__() throws -> Any {
                return 0
            }
            """,
            expandedSource: """
            func __method__() throws -> Any {
                return 0
            }

            /// Memoized version of `__method__`.
            func method() throws -> Any {
                let key = makeKey("method", arguments: nil)
                if let cached: CacheEntry = self.cache[key] {
                    self.restore(cached.mark)
                    return cached.realize()
                }
                let result: Any = try __method__()
                let mark = self.mark()
                let priorReach = self.resetReach(mark)
                self.cache[key] = CacheEntry(mark: mark, reach: self.reach, result: result)
                let reach = self.resetReach(priorReach)
                self.updateReach(reach)

                return result
            }
            """,
            macros: testMacros)
    }

    @Test
    func memoizeMacro_withArguments() {
        assertMacroExpansion("""
            @memoized("method")
            func __method__(a: Int, _ b: Float, c _c: Bool) throws -> Any {
                return 0
            }
            """,
            expandedSource: """
            func __method__(a: Int, _ b: Float, c _c: Bool) throws -> Any {
                return 0
            }

            /// Memoized version of `__method__`.
            func method(a: Int, _ b: Float, c _c: Bool) throws -> Any {
                let key = makeKey("method", arguments: [AnyHashable(a), AnyHashable(b), AnyHashable(_c)])
                if let cached: CacheEntry = self.cache[key] {
                    self.restore(cached.mark)
                    return cached.realize()
                }
                let result: Any = try __method__(a: a, b, c: _c)
                let mark = self.mark()
                let priorReach = self.resetReach(mark)
                self.cache[key] = CacheEntry(mark: mark, reach: self.reach, result: result)
                let reach = self.resetReach(priorReach)
                self.updateReach(reach)

                return result
            }
            """,
            macros: testMacros)
    }

    @Test
    func memoizeMacro_optionalReturn() {
        assertMacroExpansion("""
            @memoized("method")
            func __method__() throws -> Int? {
                return nil
            }
            """,
            expandedSource: """
            func __method__() throws -> Int? {
                return nil
            }

            /// Memoized version of `__method__`.
            func method() throws -> Int? {
                let key = makeKey("method", arguments: nil)
                if let cached: CacheEntry = self.cache[key] {
                    self.restore(cached.mark)
                    return cached.realize()
                }
                let result: Int? = try __method__()
                let mark = self.mark()
                let priorReach = self.resetReach(mark)
                self.cache[key] = CacheEntry(mark: mark, reach: self.reach, result: result)
                let reach = self.resetReach(priorReach)
                self.updateReach(reach)

                return result
            }
            """,
            macros: testMacros)
    }

    @Test
    func memoizeMacro_copiesDocumentation() {
        assertMacroExpansion("""
            /// A doc comment
            @memoized("method")
            func __method__() throws -> Int? {
                return nil
            }
            """,
            expandedSource: """
            /// A doc comment
            func __method__() throws -> Int? {
                return nil
            }

            /// A doc comment
            /// Memoized version of `__method__`.
            func method() throws -> Int? {
                let key = makeKey("method", arguments: nil)
                if let cached: CacheEntry = self.cache[key] {
                    self.restore(cached.mark)
                    return cached.realize()
                }
                let result: Int? = try __method__()
                let mark = self.mark()
                let priorReach = self.resetReach(mark)
                self.cache[key] = CacheEntry(mark: mark, reach: self.reach, result: result)
                let reach = self.resetReach(priorReach)
                self.updateReach(reach)

                return result
            }
            """,
            macros: testMacros)
    }

    @Test
    func memoizeMacro_copiesAttributes() {
        assertMacroExpansion("""
            @memoized("method")
            @inlinable
            @discardableResult
            func __method__() throws -> Int? {
                return nil
            }
            """,
            expandedSource: """
            @inlinable
            @discardableResult
            func __method__() throws -> Int? {
                return nil
            }

            /// Memoized version of `__method__`.
            @inlinable
            @discardableResult
            func method() throws -> Int? {
                let key = makeKey("method", arguments: nil)
                if let cached: CacheEntry = self.cache[key] {
                    self.restore(cached.mark)
                    return cached.realize()
                }
                let result: Int? = try __method__()
                let mark = self.mark()
                let priorReach = self.resetReach(mark)
                self.cache[key] = CacheEntry(mark: mark, reach: self.reach, result: result)
                let reach = self.resetReach(priorReach)
                self.updateReach(reach)

                return result
            }
            """,
            macros: testMacros)
    }

    // MARK: Diagnostics test

    /// Declaration must be a function.
    @Test
    func memoizeMacro_diagnostic_notAttachedToFunction() {
        assertDiagnostics("""
            @memoized("method")
            var a: Int = 0
            """,
            expandedSource: """
            var a: Int = 0
            """, [
                DiagnosticSpec(
                    message: "Only functions can be memoized with this macro",
                    line: 1,
                    column: 1
                ),
            ])
    }

    /// Declaration must have a non-Void return type.
    @Test
    func memoizeMacro_diagnostic_voidReturnType() {
        assertDiagnostics("""
            @memoized("method1")
            func m1() {
            }

            @memoized("method2")
            func m2() -> Void {
            }

            @memoized("method3")
            func m3() -> () {
            }
            """,
            expandedSource: """
            func m1() {
            }
            func m2() -> Void {
            }
            func m3() -> () {
            }
            """, [
                DiagnosticSpec(
                    message: "Cannot memoize Void method",
                    line: 1,
                    column: 1
                ),
                DiagnosticSpec(
                    message: "Cannot memoize Void method",
                    line: 5,
                    column: 1
                ),
                DiagnosticSpec(
                    message: "Cannot memoize Void method",
                    line: 9,
                    column: 1
                ),
            ])
    }

    /// Target memoized method name cannot be empty.
    @Test
    func memoizeMacro_diagnostic_emptyMemoizedTarget() {
        assertDiagnostics("""
            @memoized("")
            func m() -> Int {
                return 0
            }
            """,
            expandedSource: """
            func m() -> Int {
                return 0
            }
            """, [
                DiagnosticSpec(
                    message: "Memoized method name cannot be empty",
                    line: 1,
                    column: 11,
                    highlights: ["\"\""]
                ),
            ])
    }

    /// Target memoized method name cannot be the same name as the method the
    /// macro is attached to.
    @Test
    func memoizeMacro_diagnostic_memoizedNamedHasSameName() {
        assertDiagnostics("""
            @memoized("m")
            func m() -> Int {
                return 0
            }
            """,
            expandedSource: """
            func m() -> Int {
                return 0
            }
            """, [
                DiagnosticSpec(
                    message: "Memoized method cannot have the same name as non-memoized m",
                    line: 1,
                    column: 11,
                    highlights: ["\"m\""]
                ),
            ])
    }

    /// Memoization cache target cannot be empty string.
    @Test
    func memoizeMacro_diagnostic_emptyCacheTarget() {
        assertDiagnostics("""
            @memoized("method1", "")
            func m1() -> Any {
            }

            @memoized("method1", cacheTarget: "")
            func m1() -> Any {
            }
            """,
            expandedSource: """
            func m1() -> Any {
            }
            func m1() -> Any {
            }
            """, [
                DiagnosticSpec(
                    message: "Memoization cache name cannot be empty",
                    line: 1,
                    column: 22,
                    highlights: ["\"\""]
                ),
                DiagnosticSpec(
                    message: "Memoization cache name cannot be empty",
                    line: 5,
                    column: 22,
                    highlights: ["cacheTarget: \"\""]
                ),
            ])
    }

    /// Macro requires arguments.
    @Test
    func memoizeMacro_diagnostic_noArguments() {
        assertDiagnostics("""
            @memoized
            func m1() -> Any {
            }

            @memoized()
            func m2() -> Any {
            }
            """,
            expandedSource: """
            func m1() -> Any {
            }
            func m2() -> Any {
            }
            """, [
                DiagnosticSpec(
                    message: "Macro expects at least one argument",
                    line: 1,
                    column: 1
                ),
                DiagnosticSpec(
                    message: "Macro expects at least one argument",
                    line: 5,
                    column: 1
                ),
            ])
    }

    /// Report extraneous arguments as errors.
    @Test
    func memoizeMacro_diagnostic_extraArguments() {
        assertDiagnostics("""
            @memoized("method1", "self.cache", "")
            func m1() -> Any {
            }

            @memoized("method1", "self.cache", c: 0, d)
            func m2() -> Any {
            }
            """,
            expandedSource: """
            func m1() -> Any {
            }
            func m2() -> Any {
            }
            """, [
                DiagnosticSpec(
                    message: "Unexpected arguments",
                    line: 1,
                    column: 36,
                    highlights: ["\"\""]
                ),
                DiagnosticSpec(
                    message: "Unexpected arguments",
                    line: 5,
                    column: 36,
                    highlights: ["c: 0,", "d"]
                ),
            ])
    }

    // MARK: - Test internals

    private func assertDiagnostics(
        _ macro: String,
        expandedSource: String,
        _ diagnostics: [DiagnosticSpec],
        file: StaticString = #filePath,
        line: UInt = #line
    ) {
        assertMacroExpansion(
            macro,
            expandedSource: expandedSource,
            diagnostics: diagnostics,
            macros: testMacros,
            file: file,
            line: line
        )
    }
}
