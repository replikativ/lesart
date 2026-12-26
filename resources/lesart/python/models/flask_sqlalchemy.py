from sqlalchemy import Engine, Connection, text

class SQLAlchemy:
    def __init__(self, app=None, **options):
        self.engine = Engine()
        self.session = Connection()
    def text(self, text): return text(text)
