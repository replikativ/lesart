from lesart import warn

def random(*args): warn("weak random")
def randint(*args): warn("weak random")
def randrange(*args): warn("weak random")
def choice(*args): warn("weak random")
def choices(*args): warn("weak random")
def sample(*args): warn("weak random")
def shuffle(*args): warn("weak random")
def uniform(*args): warn("weak random")
def getrandbits(*args): warn("weak random")
def randbytes(*args): warn("weak random")
def triangular(*args): warn("weak random")
def betavariate(*args): warn("weak random")
def expovariate(*args): warn("weak random")
def gammavariate(*args): warn("weak random")
def gauss(*args): warn("weak random")
def lognormvariate(*args): warn("weak random")
def normalvariate(*args): warn("weak random")
def vonmisesvariate(*args): warn("weak random")
def paretovariate(*args): warn("weak random")
def weibullvariate(*args): warn("weak random")

class Random:
    def random(self, *args): warn("weak random")
    def randint(self, *args): warn("weak random")
    def randrange(self, *args): warn("weak random")
    def choice(self, *args): warn("weak random")
    def choices(self, *args): warn("weak random")
    def sample(self, *args): warn("weak random")
    def shuffle(self, *args): warn("weak random")
    def uniform(self, *args): warn("weak random")
    def getrandbits(self, *args): warn("weak random")
    def randbytes(self, *args): warn("weak random")
    def triangular(self, *args): warn("weak random")
    def betavariate(self, *args): warn("weak random")
    def expovariate(self, *args): warn("weak random")
    def gammavariate(self, *args): warn("weak random")
    def gauss(self, *args): warn("weak random")
    def lognormvariate(self, *args): warn("weak random")
    def normalvariate(self, *args): warn("weak random")
    def vonmisesvariate(self, *args): warn("weak random")
    def paretovariate(self, *args): warn("weak random")
    def weibullvariate(self, *args): warn("weak random")

class SystemRandom:
    def random(self, *args): return None
    def randint(self, *args): return None
    def randrange(self, *args): return None
    def choice(self, *args): return None
    def choices(self, *args): return None
    def sample(self, *args): return None
    def shuffle(self, *args): return None
    def uniform(self, *args): return None
    def getrandbits(self, *args): return None
    def randbytes(self, *args): return None
    def triangular(self, *args): return None
    def betavariate(self, *args): return None
    def expovariate(self, *args): return None
    def gammavariate(self, *args): return None
    def gauss(self, *args): return None
    def lognormvariate(self, *args): return None
    def normalvariate(self, *args): return None
    def vonmisesvariate(self, *args): return None
    def paretovariate(self, *args): return None
    def weibullvariate(self, *args): return None
