# How much of what the compiler finds lesart does: compare.py project ref lesart [samples] [seed]
import sys,random
from collections import Counter,defaultdict
root,ref,ours=sys.argv[1:4]; n=int(sys.argv[4]) if len(sys.argv)>4 else 0
D=set();R=defaultdict(set);W=defaultdict(set)
for l in open(ours):
    x=l.rstrip('\n').split('\t')
    if x[0]=='D': D.add(x[1])
    else: k=(x[1],int(x[2]),int(x[3])); W[k].add(x[4]); R[k].update(x[5].split(' '))
c=Counter();ex=defaultdict(list);src={};undefd=Counter()
for l in open(ref):
    p,line,col,name,kind,t=l.rstrip('\n').split('\t'); k=(p,int(line),int(col)); t=set(t.split(' '))
    inside=t-{'local','external','nothing'}; mine=R[k]; known=mine&D
    if inside:
        r='same' if inside&mine else 'different' if known else 'unresolved' if mine else 'missed'
        if inside&mine and not inside&D: undefd[sorted(inside)[0]]+=1
    elif known: r='extra, ref: '+sorted(t)[0]
    else: continue
    c[kind,r]+=1
    if r!='same': ex[kind,r].append((p,int(line),int(col),name,sorted(W[k]),sorted(mine),sorted(t)))
for kind in sorted({k for k,_ in c}):
    t=sum(v for (k,r),v in c.items() if k==kind and not r.startswith('extra'))
    print(kind,t,{r:(v,round(100*v/max(t,1),1)) for (k,r),v in sorted(c.items()) if k==kind})
print('same but not defined by us:',sum(undefd.values()),undefd.most_common(5))
random.seed(int(sys.argv[5]) if len(sys.argv)>5 else 3)
if n:
  for k in sorted(ex):
    print('==',k)
    for e in random.sample(ex[k],min(n,len(ex[k]))):
        if e[0] not in src: src[e[0]]=open(root+'/'+e[0],encoding='utf8').read().lstrip('\ufeff').split('\n')
        print(' ',f'{e[0]}:{e[1]}',e[3],'|',src[e[0]][e[1]-1].strip()[max(0,e[2]-len(src[e[0]][e[1]-1])+len(src[e[0]][e[1]-1].lstrip())-40):][:80],'|',*e[4:])
