from lesart import sink

class _Element:
    def xpath(self, _path, namespaces=None, extensions=None, smart_strings=True, **_variables): sink("xpath", _path)
    def find(self, path): sink("xpath", path)
    def findall(self, path): sink("xpath", path)
    def getroot(self): return _Element()

class XPath:
    def __init__(self, path): sink("xpath", path)

def parse(source, parser=None): return _Element()
def fromstring(text, parser=None): return _Element()
def XML(text, parser=None): return _Element()
