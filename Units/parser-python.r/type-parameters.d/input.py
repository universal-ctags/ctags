# Type parameters: https://docs.python.org/3/reference/compound_stmts.html#type-params
from abc import ABC, abstractmethod
from collections.abc import Awaitable, Callable, Hashable


def first[T](items: list[T], default: T) -> T:
    return items[0] if items else default


async def call[**P, R](fn: Callable[P, Awaitable[R]], *args: P.args, **kwargs: P.kwargs) -> R:
    return await fn(*args, **kwargs)


def bounds[
    K: Hashable,
    V: (dict[str, int], list[int]),  # constraints
    *Ts,
](key: K, value: V, *rest: *Ts) -> tuple[K, V]:
    local = value
    return key, local


class Box[T]:
    content: T


class Pair [K, V] (Box[K], ABC):
    @abstractmethod
    def swap[W: int](self, weight: W) -> "Pair[V, K]": ...

    class Inner[X](Box[X], metaclass=type(ABC)):
        def get(self) -> X: ...


def after(a: int) -> int: ...
