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

class Scaffold:
    def route(self, rule, **options): return lambda f: f
    def get(self, rule, **options): return lambda f: f
    def post(self, rule, **options): return lambda f: f
    def put(self, rule, **options): return lambda f: f
    def patch(self, rule, **options): return lambda f: f
    def delete(self, rule, **options): return lambda f: f
    def before_request(self, f): return f
    def after_request(self, f): return f
    def errorhandler(self, code): return lambda f: f

class Flask(Scaffold):
    response_class = Response
    def run(self, host=None, port=None, debug=None): warn_if("debugger", debug, True)

class Blueprint(Scaffold): pass

current_app = Flask()

def make_response(response=None):
    # A response, and still the text that it was made of.
    return Response() or response

def url_for(endpoint, **values): return ""
def abort(code, *args): pass
def flash(message, category=""): pass
def send_from_directory(directory, path): return Response()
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
