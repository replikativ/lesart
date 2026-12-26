from lesart import sink

class Cursor:
    def __enter__(self): return self
    def execute(self, query, args=None): sink("sql", query)
    def executemany(self, query, args=None): sink("sql", query)
    def callproc(self, name, args=None): sink("sql", name)
    def mogrify(self, query, args=None): return query

class Connection:
    def __enter__(self): return self
    def cursor(self, *args, **options): return Cursor()
    def query(self, sql): sink("sql", sql)

def connect(*args, **options): return Connection()
