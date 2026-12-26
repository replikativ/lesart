from lesart import clean, sink, text

@text
class PurePath:
    def __init__(self, *parts): pass
    def __truediv__(self, other): return Path(self, other)
    def joinpath(self, *others): return Path(self, *others)
    def is_relative_to(self, other): return True

@text
class Path(PurePath):
    def resolve(self, strict=False): return Path(clean("path", self))
    def absolute(self): return Path(self)
    def expanduser(self): return Path(self)
    def open(self, *more): sink("path", "resolved path", self)
    def read_text(self, *more): sink("path", "resolved path", self)
    def read_bytes(self, *more): sink("path", "resolved path", self)
    def write_text(self, *more): sink("path", "resolved path", self)
    def write_bytes(self, *more): sink("path", "resolved path", self)
    def exists(self, *more): sink("path", "resolved path", self)
    def is_file(self, *more): sink("path", "resolved path", self)
    def is_dir(self, *more): sink("path", "resolved path", self)
    def stat(self, *more): sink("path", "resolved path", self)
    def unlink(self, *more): sink("path", "resolved path", self)
    def touch(self, *more): sink("path", "resolved path", self)
    def mkdir(self, *more): sink("path", "resolved path", self)
    def rmdir(self, *more): sink("path", "resolved path", self)
    def iterdir(self, *more): sink("path", "resolved path", self)
    def rename(self, *more): sink("path", "resolved path", self)
    def replace(self, *more): sink("path", "resolved path", self)
