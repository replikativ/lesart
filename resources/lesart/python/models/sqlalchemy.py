from lesart import sink

def text(text): sink("sql", text)
def literal_column(text): sink("sql", text)

# What is compared in a statement is passed next to it, not as a part of it.
class Statement:
    def where(self, *conditions): return self
    def filter(self, *conditions): return self
    def filter_by(self, **values): return self
    def values(self, *args, **values): return self
    def join(self, *args, **options): return self
    def outerjoin(self, *args, **options): return self
    def select_from(self, *args): return self
    def group_by(self, *args): return self
    def having(self, *args): return self
    def order_by(self, *args): return self
    def limit(self, n): return self
    def offset(self, n): return self
    def distinct(self, *args): return self
    def options(self, *args): return self
    def returning(self, *args): return self

def select(*args): return Statement()
def insert(table): return Statement()
def update(table): return Statement()
def delete(table): return Statement()

class Connection:
    def __enter__(self): return self
    def execute(self, statement, *args, **options): sink("sql", statement)
    def scalar(self, statement, *args, **options): sink("sql", statement)
    def exec_driver_sql(self, statement, *args): sink("sql", statement)

class Engine(Connection):
    def connect(self): return Connection()
    def begin(self): return Connection()

def create_engine(url, **options): return Engine()
