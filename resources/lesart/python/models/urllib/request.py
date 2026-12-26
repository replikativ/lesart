from lesart import sink

def urlopen(url, data=None): sink("request", url)

class Request:
    def __init__(self, url, data=None): sink("request", url)
