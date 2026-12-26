from lesart import sink, user_input

def eval(source, globals=None, locals=None): sink("code", source)
def exec(source, globals=None, locals=None): sink("code", source)
def compile(source, filename, mode): sink("code", source)
def __import__(name): sink("code", name)
def open(file, mode="r"): sink("path", "resolved path", file)
def input(prompt=""): return user_input()
