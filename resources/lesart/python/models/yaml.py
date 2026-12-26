from lesart import sink

class Loader:
    def __init__(self, stream): sink("deserialize", stream)
class UnsafeLoader(Loader): pass
class CLoader(Loader): pass
class FullLoader: pass
class SafeLoader: pass
class CSafeLoader: pass

def load(stream, Loader=Loader): return Loader(stream)
def load_all(stream, Loader=Loader): return Loader(stream)
def unsafe_load(stream): sink("deserialize", stream)
def safe_load(stream): return None
def safe_load_all(stream): return None
