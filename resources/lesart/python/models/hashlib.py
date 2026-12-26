from lesart import warn, warn_if

def md5(data=b""): warn("weak hash")
def sha1(data=b""): warn("weak hash")
def new(name, data=b""): warn_if("weak hash", name, "md5", "MD5", "sha1", "SHA1", "sha-1", "SHA-1", "md4")
