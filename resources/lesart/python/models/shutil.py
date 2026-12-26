from lesart import sink

def copy(src, dst):
    sink("path", "resolved path", src)
    sink("path", "resolved path", dst)
def copy2(src, dst):
    sink("path", "resolved path", src)
    sink("path", "resolved path", dst)
def copyfile(src, dst):
    sink("path", "resolved path", src)
    sink("path", "resolved path", dst)
def copytree(src, dst):
    sink("path", "resolved path", src)
    sink("path", "resolved path", dst)
def move(src, dst):
    sink("path", "resolved path", src)
    sink("path", "resolved path", dst)
def rmtree(path): sink("path", "resolved path", path)
