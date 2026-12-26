from lesart import sink

def select(root, path, namespaces=None, **options): sink("xpath", path)
def iter_select(root, path, namespaces=None, **options): sink("xpath", path)
