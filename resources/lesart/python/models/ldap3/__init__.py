from lesart import sink

class Connection:
    def __init__(self, server, user=None, password=None): pass
    def search(self, search_base, search_filter, search_scope=None):
        sink("ldap", search_base)
        sink("ldap", search_filter)
