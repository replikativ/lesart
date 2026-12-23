# Runs the same with CPython and the demo interpreter.
import math

# Numbers
print(7 // 2, -7 // 2, 7 % -3, -7 % 3, 7 / 2, 2 ** 10, 2 ** -1, 2 ** 100, 10 / 5)
print(1_000 + 0xff, 1e16, 1.5e-7, 0.1 + 0.2, 100.0, -0.0, 3 & 6 | 8 ^ 1, 1 << 70, True + 1)
print(9223372036854775807 + 1, (2 ** 64) // 2 ** 60, round(2.5), round(3.14159, 2), abs(-3), divmod(-7, 2))
print(1 < 2 < 3, 1 < 3 < 2, 1 == 1.0, "a" < "b", not 0, None is None, 3 in [1, 2, 3], "x" not in "abc")
print(int("42") + int("ff", 16), float("1.5"), int(-3.7), str(12) + "!", bool([]), bool("x"), math.sqrt(16), math.floor(2.7))

# Text
name, amount = "Ada", 1234567.891
print(f"{name!r:>8}|{name:<6}|{name:^7}|{amount:,.2f}|{42:05d}|{0.256:.1%}|{255:x}|{{}}|{amount=}")
width = 10
print(f"{name:>{width}}", 'it\'s', "tab\tnew\\n", r"raw\n", "éa"[0], "a" "b", """two
lines""")
print("a,b,,c".split(","), " x  y ".split(), "-".join(["1", "2"]), "Hello"[::-1], "Hello"[1:-1], "ab" * 3, "hello world".title())
print("abc".upper(), "  x ".strip(), "xxabxx".strip("x"), "a-b".replace("-", "+"), "abc".find("c"), "banana".count("an"), repr("it's"), ["q'\""])

# Collections
xs = [3, 1, 2]
ys = xs
xs += [5]
xs.append(4)
xs[0] = 30
print(xs, ys is xs, xs[-1], xs[1:3], xs[::2], sorted(xs), sorted(xs, reverse=True), len(xs), sum(xs), min(xs), max(xs))
first, *rest, last = xs
(a, b), c = (1, 2), 3
print(first, rest, last, a, b, c, (1,), (), [1, [2, (3, "x")]])
d = {"b": 1, "a": [2]}
d["c"] = d.get("missing", 0) + 1
d["b"] += 5
print(d, "a" in d, list(d), list(d.items()), d.pop("b"), len(d), {**d, "z": None}, {k: v for k, v in zip("xy", range(2))})
print([(i, j) for i in range(3) for j in range(i) if i != j], {x % 2 for x in [1, 3]}, sum(x * x for x in range(5)), {1, 2} & {2, 3})
print(list(map(lambda x: x + 1, [1, 2])), list(filter(None, [0, 1, 2])), any([0, 1]), all([]), list(enumerate("ab", 1)), list(reversed([1, 2])))
words = "the cat the dog the end".split()
counts = {}
for w in words:
    counts[w] = counts.get(w, 0) + 1
print(sorted(counts.items(), key=lambda pair: (-pair[1], pair[0])))
del counts["the"]
print(counts, [1, 2] == [1, 2], (1, 2) < (1, 3), [1] + [2], max("apple", "fig", key=len), dict(a=1), set())


# Functions
def f(a, b=2, *args, c=3, **more):
    return a, b, args, c, more


print(f(1), f(1, 5, 6, 7, c=8, d=9), f(*[1, 2, 3], **{"c": 4}), f(b=1, a=0))


def counter():
    n = 0

    def step(by=1):
        nonlocal n
        n += by
        return n

    return step


one, two = counter(), counter()
print(one(), one(), two(10), one())
total = 0


def add(x):
    global total
    total += x


add(3); add(4)
print(total, (lambda x, y=1: x + y)(2), [g() for g in [lambda i=i: i for i in range(3)]], [g() for g in [lambda: i for i in range(3)]])


def fib(n): return n if n < 2 else fib(n - 1) + fib(n - 2)


print([fib(i) for i in range(12)], fib.__name__)


def twice(f):
    def g(*args):
        return f(f(*args))
    return g


@twice
def inc(x):
    return x + 1


print(inc(1))

# Loops
for i in range(10):
    if i % 2:
        continue
    if i > 6:
        break
    print(i, end=" ")
else:
    print("never")
while True:
    i -= 1
    if i < 3: break
for x in []:
    pass
else:
    print("else", i)


# Classes
class Shape:
    count = 0

    def __init__(self, name):
        self.name = name
        Shape.count += 1

    def area(self):
        return 0

    @property
    def label(self):
        return f"{self.name} of {self.area():.1f}"

    def __repr__(self):
        return f"<{self.label}>"

    def __lt__(self, other):
        return self.area() < other.area()


class Square(Shape):
    def __init__(self, side):
        super().__init__("square")
        self.side = side

    def area(self):
        return self.side ** 2

    def __eq__(self, other):
        return isinstance(other, Square) and self.side == other.side

    @staticmethod
    def unit():
        return Square(1)


shapes = [Square(3), Shape("dot"), Square.unit()]
print(shapes, sorted(shapes), Shape.count, shapes[0].count, Square(2) == Square(2), Square(2) != Square(3), isinstance(shapes[0], Shape))


class Vector:
    def __init__(self, *xs): self.xs = xs
    def __add__(self, other): return Vector(*[a + b for a, b in zip(self.xs, other.xs)])
    def __mul__(self, k): return Vector(*[a * k for a in self.xs])
    def __rmul__(self, k): return self * k
    def __len__(self): return len(self.xs)
    def __getitem__(self, i): return self.xs[i]
    def __iter__(self): return iter_of(self.xs)
    def __contains__(self, x): return x in self.xs
    def __str__(self): return "(" + ", ".join(str(x) for x in self.xs) + ")"
    def __call__(self, i): return self.xs[i]


class iter_of:
    def __init__(self, xs): self.xs, self.i = xs, 0
    def __iter__(self): return self

    def __next__(self):
        if self.i >= len(self.xs):
            raise StopIteration
        self.i += 1
        return self.xs[self.i - 1]


v = 2 * (Vector(1, 2) + Vector(3, 4))
print(v, len(v), v[0], [x for x in v], 12 in v, v(1), hasattr(v, "xs"), getattr(v, "no", None))


class A:
    def who(self): return ["A"]


class B(A):
    def who(self): return ["B"] + super().who()


class C(A):
    def who(self): return ["C"] + super().who()


class D(B, C):
    def who(self): return ["D"] + super().who()


print(D().who())


# Exceptions
class Failed(ValueError):
    def __init__(self, code):
        super().__init__(f"code {code}")
        self.code = code


def attempt(f):
    try:
        value = f()
    except Failed as e:
        return "failed", e.code, str(e)
    except (KeyError, IndexError) as e:
        return type(e).__name__, str(e)
    except Exception as e:
        return type(e).__name__, str(e)
    else:
        return "fine", value
    finally:
        print("done", end="; ")


def fails(): raise Failed(3)
def local():
    print(later)
    later = 1


print(attempt(fails))
print(attempt(lambda: {}["k"]))
print(attempt(lambda: [1][5]))
print(attempt(lambda: 1 / 0))
print(attempt(lambda: "a" + 1 if False else 1 + "a"))
print(attempt(lambda: undefined))
print(attempt(local))
print(attempt(lambda: int("x")))
print(attempt(lambda: None.x))
print(attempt(lambda: 5))
def early():
    for i in range(3):
        try:
            if i == 1: return i
        finally:
            print("finally", i, end="; ")
print(early())
try:
    try:
        raise ValueError("a")
    except ValueError:
        raise
except ValueError as e:
    print("again", e, repr(e))
if (n := len("four")) > 3:
    print(n)
x = 1 if n == 5 else \
    2  # and a comment
assert x == 2, "no"
print(x)
