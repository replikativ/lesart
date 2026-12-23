import sys,re
# What rust-analyzer finds, of its index in the format SCIP: rust.py scip project regex out
scip,root,rx,out=sys.argv[1:5]
def msg(b):
    i=0;n=len(b)
    def var():
        nonlocal i
        r=s=0
        while True:
            x=b[i];i+=1;r|=(x&127)<<s;s+=7
            if x<128: return r
    while i<n:
        t=var();f,w=t>>3,t&7
        if w==0: yield f,var()
        elif w==2: l=var();yield f,b[i:i+l];i+=l
        elif w==5: yield f,b[i:i+4];i+=4
        else: yield f,b[i:i+8];i+=8
def ints(b):
    r=[];v=s=0
    for x in b:
        v|=(x&127)<<s;s+=7
        if x<128: r.append(v);v=s=0
    return r
docs=[];data=open(scip,'rb').read()
for f,v in msg(data):
    if f==2:
        d={'o':[]}
        for g,w in msg(v):
            if g==1: d['p']=w.decode()
            elif g==2:
                o={'r':0}
                for h,x in msg(w):
                    if h==1: o['at']=ints(x)
                    elif h==2: o['s']=x.decode()
                    elif h==3: o['r']=x
                d['o'].append(o)
        docs.append(d)
own=set()
for d in docs:
    for o in d['o']:
        if o['r']&1 and not o['s'].startswith('local'): own.add(o['s'].split(' ')[2])
types={}
tok=re.compile(r'`((?:[^`]|``)+)`|([\w$+-]+)')
def parse(s):
    _,_,pkg,ver,d=s.split(' ',4) if s.count(' ')>=4 else (0,0,0,0,'')
    return pkg.replace('-','_'),d
short=lambda t: re.sub(r"<.*","",re.sub(r"^(&(\s*'\w+)?\s*(mut )?|dyn )+","",t)).split('::')[-1].strip()
def pieces(d):
    r=[];i=0
    while i<len(d):
        if d[i]=='[':
            m=re.compile(r'\[(?:`((?:[^`]|``)*)`|([^\]]*))\]').match(d,i); r.append(('[',m.group(1) or m.group(2)));i=m.end();continue
        m=re.compile(r'(?:`((?:[^`]|``)+)`|([\w$+-]+))(/|#|\(\w*\)\.|\.|:|!)').match(d,i)
        if not m: return None
        r.append((m.group(3)[-2:] if '(' in m.group(3) else m.group(3),m.group(1) or m.group(2)));i=m.end()
    return r
for d in docs:
    for o in d['o']:
        if o['r']&1 and not o['s'].startswith('local'):
            pkg,x=parse(o['s']);ps=pieces(x)
            if ps and ps[-1][0]=='#' and all(k=='/' for k,_ in ps[:-1]): types.setdefault((pkg,ps[-1][1]),set()).add('.'.join([pkg]+[n for _,n in ps[:-1] if n!='crate']+[ps[-1][1]]))
def name(s):
    if s.startswith('local'): return 'local'
    if s.split(' ')[2] not in own: return 'external'
    pkg,x=parse(s);ps=pieces(x)
    if not ps: return 'local'
    if ps[-1][0]=='/': return None
    mods=[n for k,n in ps if k=='/' and n!='crate']; rest=[(k,n) for k,n in ps if k!='/']
    base='.'.join([pkg]+mods)
    if rest and rest[0]==('#','impl'):
        t=short(rest[1][1]); rest=[r for r in rest[1:] if r[0]!='[']; c=types.get((pkg,t),set()); q=base+'.'+t
        if q not in c:
            if len(c)==1: q=next(iter(c))
            else: return 'local' if not c else ' '.join(sorted(c))
        return q+''.join('.'+n for _,n in rest)
    if any(k=='[' for k,_ in rest): return 'local'
    return base+''.join('.'+n for _,n in rest)
w=open(out,'w');fs=[];n=0
for d in docs:
    if not re.fullmatch(rx,d['p']): continue
    try: t=open(root+'/'+d['p'],encoding='utf8').read()
    except OSError: continue
    fs.append(d['p']);lines=t.split('\n');skip=set()
    for m in re.finditer(r'^[ \t]*(?:pub(?:\([^)]*\))?\s+)?use\s[^;]*;',t,re.M): a=t.count('\n',0,m.start());skip.update(range(a,a+m.group(0).count('\n')+1))
    at={}
    for o in d['o']:
        if o['r']&1 or o['at'][0] in skip: continue
        a=name(o['s'])
        if a: at.setdefault(tuple(o['at'][:2]),(o['at'],set()))[1].add(a)
    for (l,c),(r,ns) in sorted(at.items()):
        b=lines[l].encode(); pre=b[:c].decode(errors='replace'); tx=b[c:r[2] if len(r)==3 else None].decode(errors='replace')
        if tx in('Self','self','super','crate','?') or not re.match(r'[\w]',tx): continue
        if len(ns)>1: ns-={'local','external'} if ns-{'local','external'} else set()
        w.write('\t'.join([d['p'],str(l+1),str(len(pre.encode('utf-16-le'))//2),tx,'member' if pre.rstrip().endswith('.') else 'name',' '.join(sorted(ns))])+'\n');n+=1
w.close();open(out+'.files','w').write('\n'.join(fs));print(len(fs),'files',n,'references',sorted(own))
