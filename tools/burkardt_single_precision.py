"""Single-precision check of the Burkardt modules burkardt_modules.py writes.

Each test is built as generated (double precision) and with every
kind(<literal with a d exponent>) made single, kind(1.0d+00) as
kind(1.0e+00); both are run, and their numbers compared to about 1e-3
relative (with a small absolute floor for values near zero). Each test is
sorted into: same, agrees, differs (how many numbers), differs (layout),
exit status differs, single times out, or single fails to build (gfortran's
first error and the source line), in WORK/results.txt.

Usage: python tools/burkardt_single_precision.py MODULES WORK
(MODULES: the directory burkardt_modules.py wrote; WORK: a scratch
directory, each test's files deleted when it is done).
"""
import os,re,sys,subprocess,shutil,glob,concurrent.futures
from collections import Counter
M=sys.argv[1]; W=sys.argv[2]
USE=re.compile(r'(?im)^\s*use\s*(?:,\s*non_intrinsic\s*)?(?:::)?\s*(\w+)')
DLIT=r'[0-9]*\.?[0-9]+[dD][+-]?[0-9]+'
KIND=re.compile(r'(?i)\bkind\s*\(\s*(\(\s*'+DLIT+r'\s*,\s*'+DLIT+r'\s*\)|'+DLIT+r')\s*\)')
NUM=re.compile(rb'[-+]?(?:\d+\.\d*|\.\d+|\d+)(?:[eEdD][-+]?\d+)?')
def src_of(mod):
    m=mod.lower(); d=m[:-4] if m.endswith('_mod') else m
    p=os.path.join(M,d,d+'.f90')
    return p if os.path.exists(p) else None
def files_for(test):
    order=[];seen=set()
    def visit(p):
        if p in seen: return
        seen.add(p)
        for u in USE.findall(open(p,encoding='utf-8',errors='replace').read()):
            q=src_of(u)
            if q and q!=p: visit(q)
        order.append(p)
    visit(test)
    # (A test copied as written calls its library's procedures as external
    # ones, with no USE: link the library of its name.)
    if len(order)==1:
        lib=os.path.basename(test)[:-len('_test.f90')]
        q=os.path.join(M,lib,lib+'.f90')
        if os.path.exists(q): order.insert(0,q)
    return order
def single(text):
    n=[0]
    def rep(m):
        n[0]+=1
        return re.sub(r'[dD]',lambda _:'e',m.group(0).replace('kind','\0')).replace('\0','kind')
    return KIND.sub(rep,text),n[0]
def run(cmd,cwd,t):
    try:
        r=subprocess.run(cmd,cwd=cwd,capture_output=True,timeout=t,stdin=subprocess.DEVNULL)
        return r.returncode,r.stdout,r.stderr
    except subprocess.TimeoutExpired: return None,b'',b'timeout'
def close(a,b):
    try: x=float(a.replace(b'd',b'e').replace(b'D',b'e')); y=float(b.replace(b'd',b'e').replace(b'D',b'e'))
    except ValueError: return a==b
    if x==y: return True
    return abs(x-y)<=1e-3*max(abs(x),abs(y))+1e-4
def build(fs,w,tag):
    d=os.path.join(w,tag); os.makedirs(d,exist_ok=True)
    rc,o,e=run(['gfortran','-O0','-w','-J',d,'-o',os.path.join(d,'p.exe')]+fs,d,600)
    return rc,(o+e).decode(errors='replace')
def one(td):
    name=os.path.basename(td); test=os.path.join(td,name+'.f90')
    if not os.path.exists(test): return name,'no test file','',0
    w=os.path.join(W,name); os.makedirs(w,exist_ok=True)
    fs=files_for(test)
    sfs=[];nk=0
    os.makedirs(os.path.join(w,'src'),exist_ok=True)
    for f in fs:
        t,n=single(open(f,encoding='utf-8',errors='replace').read()); nk+=n
        q=os.path.join(w,'src',os.path.basename(f)); open(q,'w',encoding='utf-8',newline='').write(t); sfs.append(q)
    data=[f for f in os.listdir(td) if not f.endswith('.f90')]
    for tag in ('d','s'):
        os.makedirs(os.path.join(w,tag),exist_ok=True)
        for f in data: shutil.copy(os.path.join(td,f),os.path.join(w,tag))
    rc,msg=build(fs,w,'d')
    if rc!=0: return name,'double fails to build','',nk
    rc,msg=build(sfs,w,'s')
    if rc!=0:
        ls=[l for l in msg.splitlines() if 'Error' in l]
        where=[l for l in msg.splitlines() if re.match(r'.*\.f90:\d+:\d+:',l)]
        src=''
        if where:
            m=re.match(r'(.*\.f90):(\d+):',where[0])
            try: src=open(m.group(1),encoding='utf-8',errors='replace').read().splitlines()[int(m.group(2))-1].strip()
            except Exception: pass
        return name,'single fails to build',(ls[0] if ls else '?')+' | '+src[:100],nk
    a=run([os.path.join(w,'d','p.exe')],os.path.join(w,'d'),120)
    b=run([os.path.join(w,'s','p.exe')],os.path.join(w,'s'),120)
    shutil.rmtree(w,ignore_errors=True)
    if b[0] is None: return name,'single times out','',nk
    if a[0] is None: return name,'double times out','',nk
    if a[0]!=b[0]: return name,'exit status differs','%s/%s %s'%(a[0],b[0],b[2][-200:].decode(errors='replace').strip().replace('\n',' ')),nk
    if a[1]==b[1]: return name,'same','',nk
    x=NUM.split(a[1]); y=NUM.split(b[1]); nx=NUM.findall(a[1]); ny=NUM.findall(b[1])
    if len(nx)!=len(ny) or [s.strip() for s in x]!=[s.strip() for s in y]: return name,'differs (layout)','',nk
    bad=sum(1 for p,q in zip(nx,ny) if not close(p,q))
    if bad==0: return name,'agrees','',nk
    return name,'differs','%d of %d numbers'%(bad,len(nx)),nk
tests=sorted(glob.glob(os.path.join(M,'*_test')))
with concurrent.futures.ThreadPoolExecutor(2) as ex: res=list(ex.map(one,tests))
with open(os.path.join(W,'results.txt'),'w',encoding='utf-8') as f:
    for r in res: f.write('\t'.join(map(str,r))+'\n')
print(Counter(r[1] for r in res))
