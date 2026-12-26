from lesart import clean

def escape_filter_chars(text, encoding=None): return clean("ldap", text)
