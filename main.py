import os,json,urllib.request as R
U=os.environ['MAKEFUN_ENV_URL']
D=[(1,1),(1,-1),(-1,1),(-1,-1)]
S=[];J=[]
for i in range(32):
 r=i//4;f=2*(i%4)+(r&1);s=[];j=[]
 for dr,df in D:
  a=r+dr;b=f+df
  s.append(a*4+b//2 if 0<=a<8 and 0<=b<8 else -1)
  a=r+2*dr;b=f+2*df
  j.append(a*4+b//2 if 0<=a<8 and 0<=b<8 else -1)
 S.append(tuple(s));J.append(tuple(j))
PM=[];PK=[]
for i in range(32):
 r=i//4;f=2*(i%4)+(r&1);c=int(2*(3-abs(f-3.5)))
 PM.append(100+6*r+c);PK.append(300+c)
BUD=10000
N=[0]
TT={}
H={}
class A(Exception):pass
def ev(bm,bk,wm,wk,t):
 v=0
 for p,T,g in ((bm,PM,1),(bk,PK,1),(wm,PM,-1),(wk,PK,-1)):
  while p:
   b=p&-p;i=b.bit_length()-1;p^=b
   v+=g*T[i if g>0 else (7-(i//4))*4+(i%4)]
 return v if t==0 else -v
def gen(om,ok,em,ek,t):
 oc=om|ok|em|ek;en=em|ek;cp=[]
 def jp(s,a,b,c,d,o,pa,cc):
  k=(b>>s)&1;ds=range(4) if k else (range(2) if t==0 else range(2,4));f=0
  for x in ds:
   l=J[s][x];md=S[s][x]
   if l>=0 and ((c|d)>>md)&1 and not (o>>l)&1:
    f=1;nm=a;nk=b;ne=c;nw=d
    if k:nk^=(1<<s)|(1<<l)
    else:
     nm^=1<<s
     if l//4==(7 if t==0 else 0):nk|=1<<l
     else:nm|=1<<l
    if (c>>md)&1:ne^=1<<md
    else:nw^=1<<md
    if not k and l//4==(7 if t==0 else 0):cp.append((pa+(l,),cc+(md,)))
    else:jp(l,nm,nk,ne,nw,o^(1<<s)^(1<<md)^(1<<l),pa+(l,),cc+(md,))
  if not f and cc:cp.append((pa,cc))
 p=om|ok
 while p:
  b=p&-p;s=b.bit_length()-1;p^=b
  jp(s,om,ok,em,ek,oc,(s,),())
 if cp:return cp
 mv=[]
 for p,ds in ((om,range(2) if t==0 else range(2,4)),(ok,range(4))):
  while p:
   b=p&-p;s=b.bit_length()-1;p^=b
   for x in ds:
    l=S[s][x]
    if l>=0 and not (oc>>l)&1:mv.append(((s,l),()))
 return mv
def nx(om,ok,em,ek,t,mv):
 pa,cc=mv;s=pa[0];e=pa[-1];nm=om;nk=ok
 if (ok>>s)&1:nk^=(1<<s)|(1<<e)
 else:
  nm^=1<<s
  if e//4==(7 if t==0 else 0):nk|=1<<e
  else:nm|=1<<e
 ne=em;nw=ek
 for c in cc:
  if (em>>c)&1:ne^=1<<c
  else:nw^=1<<c
 return (nm,nk,ne,nw) if t==0 else (ne,nw,nm,nk)
def qs(bm,bk,wm,wk,t,a,b,pl):
 N[0]+=1
 if N[0]>BUD:raise A
 st=ev(bm,bk,wm,wk,t)
 if st>=b:return b
 if st>a:a=st
 om,ok=(bm,bk) if t==0 else (wm,wk)
 em,ek=(wm,wk) if t==0 else (bm,bk)
 mv=gen(om,ok,em,ek,t)
 if not mv:return -9999+pl
 if not mv[0][1]:return a
 for mv in mv:
  v=-qs(*nx(om,ok,em,ek,t,mv),t^1,-b,-a,pl+1)
  if v>=b:return b
  if v>a:a=v
 return a
def sr(bm,bk,wm,wk,t,d,a,b,pl):
 N[0]+=1
 if N[0]>BUD:raise A
 om,ok=(bm,bk) if t==0 else (wm,wk)
 em,ek=(wm,wk) if t==0 else (bm,bk)
 mv=gen(om,ok,em,ek,t)
 if not mv:return -9999+pl
 if d<=0:return qs(bm,bk,wm,wk,t,a,b,pl)
 key=(bm,bk,wm,wk,t);e=TT.get(key)
 if e and e[0]>=d:
  if e[2]==0:return e[1]
  if e[2]==1 and e[1]>=b:return e[1]
  if e[2]==2 and e[1]<=a:return e[1]
 mv.sort(key=lambda m:sum(300 if (ek>>c)&1 else 100 for c in m[1])+H.get(m,0),reverse=True)
 if e and e[3] in mv:mv.remove(e[3]);mv.insert(0,e[3])
 bs=-99999;bf=None;al=a
 for m in mv:
  v=-sr(*nx(om,ok,em,ek,t,m),t^1,d-1,-b,-al,pl+1)
  if v>bs:bs=v;bf=m
  if v>al:al=v
  if al>=b:H[m]=H.get(m,0)+d*d;break
 if len(TT)>200000:TT.clear()
 TT[key]=(d,bs,2 if bs<=a else 1 if bs>=b else 0,bf)
 return bs
def best(bm,bk,wm,wk,t):
 om,ok=(bm,bk) if t==0 else (wm,wk)
 em,ek=(wm,wk) if t==0 else (bm,bk)
 mv=gen(om,ok,em,ek,t)
 if len(mv)==1:return mv[0]
 N[0]=0;bmv=mv[0]
 for d in range(1,13):
  try:
   a=-99999;bb=mv[0]
   for m in mv:
    v=-sr(*nx(om,ok,em,ek,t,m),t^1,d-1,-99999,-a,1)
    if v>a:a=v;bb=m
   bmv=bb
  except A:break
 return bmv
def nm(i):
 r=i//4;f=2*(i%4)+(r&1);return chr(97+f)+str(r+1)
def post(p,b):
 q=R.Request(U+p,data=json.dumps(b).encode(),headers={'Content-Type':'application/json'})
 with R.urlopen(q) as r:return json.load(r)
while True:
 g=post('/game',{})
 if g.get('status')=='done':break
 if g.get('status')!='your_move':continue
 p=g['position'].split();s=p[0];t=0 if p[1]=='b' else 1
 bm=bk=wm=wk=0
 for i,ch in enumerate(s):
  if ch=='b':bm|=1<<i
  elif ch=='B':bk|=1<<i
  elif ch=='w':wm|=1<<i
  elif ch=='W':wk|=1<<i
 m=best(bm,bk,wm,wk,t)
 post('/move',{'game':g['game'],'move':''.join(nm(x) for x in m[0])})
