# Edge cases where Cython keywords appear as ordinary Python names
cdef: int = 4
cpdef: str = "a"

from pkg import inline as inl
from pkg import cdef as cd
from cdef import foo
from cimport import bar
from .cimport import baz
import inline as inl2


class Options:
    cdef: int = 0

    @inline(1)
    def cdef(self, source: int):
        pass


def last(inline, cdef: int, extern=None):
    return inline
