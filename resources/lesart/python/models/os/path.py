from lesart import clean, sink

def exists(path): sink("path", "resolved path", path)
def isfile(path): sink("path", "resolved path", path)
def isdir(path): sink("path", "resolved path", path)
def islink(path): sink("path", "resolved path", path)
def getsize(path): sink("path", "resolved path", path)
def getmtime(path): sink("path", "resolved path", path)
def lexists(path): sink("path", "resolved path", path)
def normpath(path): return clean("path", path)
def abspath(path): return clean("path", path)
def realpath(path, strict=False): return clean("path", path)
def basename(p): return clean("path", "resolved path", p)
