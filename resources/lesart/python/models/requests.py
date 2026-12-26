from lesart import sink, warn_if

def get(url, *args, verify=True, **options):
    sink("request", url)
    warn_if("no check of the certificate", verify, False)
def post(url, *args, verify=True, **options):
    sink("request", url)
    warn_if("no check of the certificate", verify, False)
def put(url, *args, verify=True, **options):
    sink("request", url)
    warn_if("no check of the certificate", verify, False)
def patch(url, *args, verify=True, **options):
    sink("request", url)
    warn_if("no check of the certificate", verify, False)
def delete(url, *args, verify=True, **options):
    sink("request", url)
    warn_if("no check of the certificate", verify, False)
def head(url, *args, verify=True, **options):
    sink("request", url)
    warn_if("no check of the certificate", verify, False)
def options(url, *args, verify=True, **options):
    sink("request", url)
    warn_if("no check of the certificate", verify, False)
def request(method, url, verify=True, **options):
    sink("request", url)
    warn_if("no check of the certificate", verify, False)

class Session:
    def __enter__(self): return self
    def get(self, url, *args, verify=True, **options):
        sink("request", url)
        warn_if("no check of the certificate", verify, False)
    def post(self, url, *args, verify=True, **options):
        sink("request", url)
        warn_if("no check of the certificate", verify, False)
    def put(self, url, *args, verify=True, **options):
        sink("request", url)
        warn_if("no check of the certificate", verify, False)
    def patch(self, url, *args, verify=True, **options):
        sink("request", url)
        warn_if("no check of the certificate", verify, False)
    def delete(self, url, *args, verify=True, **options):
        sink("request", url)
        warn_if("no check of the certificate", verify, False)
    def head(self, url, *args, verify=True, **options):
        sink("request", url)
        warn_if("no check of the certificate", verify, False)
    def request(self, method, url, verify=True, **options):
        sink("request", url)
        warn_if("no check of the certificate", verify, False)
