from lesart import sink

class Popen:
    def __init__(self, args, shell=False): sink("command", args)
    def __enter__(self): return self

def run(args, shell=False): sink("command", args)
def call(args, shell=False): sink("command", args)
def check_call(args, shell=False): sink("command", args)
def check_output(args, shell=False): sink("command", args)
def getoutput(cmd): sink("command", cmd)
def getstatusoutput(cmd): sink("command", cmd)
