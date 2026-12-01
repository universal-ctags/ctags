# Cython syntax combined with soft keywords
from pkg cimport cy_sym as cy_alias
from . cimport rel_sym
from .. cimport rel_sym2

cdef inline (int) cy_func(int inline):
    return inline
