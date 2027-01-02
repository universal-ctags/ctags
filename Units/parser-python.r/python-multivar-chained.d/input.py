A0 = A1 = A2 = None
B0 = B1, B2 = B3 = 1, 2
C0, C1 = C2 = (1, 2)
D0 = D1 = lambda x, y=1: x + y
E0 = E1 = E2 = \
    E3 = 1


class Shape:
    def area(self):
        pass

    size = surface = area
    size.unit = size.factors[0] = size.get("a", b=1).c = factor = 1
    copy = size; other = another = size


# Not chained
x0 = y0 == z0
x1 = y1 <= z1
x2 = y2 if y1 else lambda y3=1, y4=2: y3 + y4
x3 = y5(y6=1, y7=2)
x4 = y8, y9
x5 = [y10
      for y10 in "a"]
x6 = y11 if y12 else y13
x7 = 0.
x8 = 0., 1.
x9 = 0


def f():
    a = b = 1
    return a, b
