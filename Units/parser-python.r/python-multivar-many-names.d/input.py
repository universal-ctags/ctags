A, B, C, D, E, F, G, H, I = range(9)


class Color:
    A1, A2, A3, A4, A5, A6, A7, A8 = range(8)
    B1, B2, B3, B4, B5, B6, B7, B8, B9, B10 = (
        1, 2, 3, 4, 5,
        6, 7, 8, lambda x: x, 10)
    C1, C2, C3, C4, C5, C6, C7, C8, C9, C10 = \
        1, 2, 3, 4, 5, \
        6, 7, 8, lambda x: x, 10


def f():
    a, b, c, d, e, f, g, h, i, j = range(10)
