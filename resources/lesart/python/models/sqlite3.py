from lesart import sink

class Cursor:
    def execute(self, sql, parameters=()):
        sink("sql", sql)
        return self
    def executemany(self, sql, parameters):
        sink("sql", sql)
        return self
    def executescript(self, script):
        sink("sql", script)
        return self

class Connection:
    def __enter__(self): return self
    def cursor(self): return Cursor()
    def execute(self, sql, parameters=()): return self.cursor().execute(sql, parameters)
    def executemany(self, sql, parameters): return self.cursor().executemany(sql, parameters)
    def executescript(self, script): return self.cursor().executescript(script)

def connect(database): return Connection()
