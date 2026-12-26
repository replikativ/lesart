from lesart import sink

def loads(data): sink("deserialize", data)
def load(file): sink("deserialize", file)

class Unpickler:
    def __init__(self, file): sink("deserialize", file)
