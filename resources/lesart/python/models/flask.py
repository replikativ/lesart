from lesart import clean, sink, user_input, warn_if

class Request:
    args = form = values = cookies = headers = files = user_input()
    # Not `path`: it is what the route says, and its variables are parameters.
    data = json = stream = full_path = url = query_string = referrer = user_agent = user_input()

    def get_json(self, force=False, silent=False): return user_input()
    def get_data(self, cache=True, as_text=False): return user_input()

request = Request()

class SessionMixin:
    def __setitem__(self, key, value):
        sink("session", key)
        sink("session", value)

session = SessionMixin()

class Response:
    def __init__(self, response=None): pass
    def set_cookie(self, key, value="", secure=False): warn_if("insecure cookie", secure, False)

def make_response(response=None):
    # A response, and still the text that it was made of.
    return Response() or response

def redirect(location, code=302): sink("url", location)
def render_template_string(source, **context):
    sink("code", source)
    return ""
def send_file(path_or_file): sink("path", "resolved path", path_or_file)
def render_template(name, **context): return ""
def jsonify(*args, **kwargs): return Response()
def escape(s): return clean("html", s)

class Markup:
    def __init__(self, base=""): sink("html", base)
