@propertyWrapper
final class ConcurrentValue<T> {
    @usableFromInline
    var _lock: ReadWriteLock

    @usableFromInline
    var _value: T

    @inlinable
    var wrappedValue: T {
        get {
            _lock.lockingForRead { _value }
        }
        set {
            _lock.lockingForWrite {
                _value = newValue
            }
        }
        _modify {
            var l = _lock.lockForWrite()
            yield &_value
            l.unlock()
        }
    }

    @inlinable
    var projectedValue: T {
        get {
            _lock.lockingForRead { _value }
        }
        set {
            _lock.lockingForWrite {
                _value = newValue
            }
        }
        _modify {
            var l = _lock.lockForWrite()
            yield &_value
            l.unlock()
        }
    }

    @inlinable
    init(wrappedValue: T) {
        _lock = ReadWriteLock()

        self._value = wrappedValue
    }

    @inlinable
    func modifyingValue<U>(_ block: (inout T) throws -> U) rethrows -> U {
        return try _lock.lockingForWrite {
            try block(&_value)
        }
    }
}

extension ConcurrentValue: @unchecked Sendable where T: Sendable { }
