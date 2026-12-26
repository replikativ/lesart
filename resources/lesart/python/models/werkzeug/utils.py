from lesart import clean, sink

def secure_filename(filename): return clean("path", "resolved path", filename)
def safe_join(directory, *paths): return clean("path", "resolved path", directory)
def redirect(location, code=302): sink("url", location)
def escape(s): return clean("html", s)
