from lesart import clean, sink

class Template:
    def __init__(self, source, **options): sink("code", source)

class Environment:
    def __init__(self, **options): pass
    def from_string(self, source): sink("code", source)

def escape(s): return clean("html", s)
