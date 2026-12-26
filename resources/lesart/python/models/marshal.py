from lesart import sink

def loads(data): sink("deserialize", data)
def load(file): sink("deserialize", file)
