import os,json,urllib.request as U
S=[];D={};N=[];MV=[];KV=[];JF=[];JB=[];JK=[];MD=[-1]*1024
for i in range(32):
 r=i//4;f=2*(i%4)+(r&1);n=chr(97+f)+str(r+1);S.append(n);D[n]=i;d=[];jf=[];jb=[];c=3-abs(2*f-7)//2;MV.append(100+r*4+c*2+6*(r==0)+r*r*(r>4));KV.append(185+c*3+(3-abs(2*r-7)//2)*2)
 for k,(x,y) in enumerate(((-1,1),(1,1),(-1,-1),(1,-1))):
  a=f+x;b=r+y;t=b*4+a//2 if 0<=a<8 and 0<=b<8 else -1;d.append(t);a=f+2*x;b=r+2*y
  if t>=0 and 0<=a<8 and 0<=b<8: (jf if k<2 else jb).append((t,b*4+a//2))
 N.append(d);JF.append(jf);JB.append(jb);JK.append(jf+jb)
 for m,t in jf+jb: MD[i*32+t]=m
def cap(b,i,s,p,path,out):
 z=0
 for m,t in (JK[i] if abs(p)==2 else (JF[i] if s>0 else JB[i])):
  if b[m]*s<0 and b[t]==0:
   z=1;nb=b[:];nb[i]=0;nb[m]=0
   if abs(p)==1 and t//4==(7 if s>0 else 0): nb[t]=2*s;out.append(path+[t])
   else: nb[t]=p;cap(nb,t,s,p,path+[t],out)
 if not z and len(path)>1: out.append(path)
def gen(b,s):
 c=[]
 for i,p in enumerate(b):
  if p*s>0:
   for m,t in (JK[i] if abs(p)==2 else (JF[i] if s>0 else JB[i])):
    if b[m]*s<0 and b[t]==0: cap(b,i,s,p,[i],c);break
 return c or [[i,t] for i,p in enumerate(b) if p*s>0 for t in (N[i] if abs(p)==2 else (N[i][:2] if s>0 else N[i][2:])) if t>=0 and b[t]==0]
def app(b,m,s,nc):
 nb=b[:];i=m[0];p=nb[i];nb[i]=0;cp=0
 for a,c in zip(m,m[1:]):
  if abs(c//4-a//4)==2: nb[MD[a*32+c]]=0;cp=1
 if abs(p)==1 and m[-1]//4==(7 if s>0 else 0): p=2*s
 nb[m[-1]]=p;return nb,0 if cp else nc+1
def ev(b,s):
 sc=mt=tt=0
 for i,p in enumerate(b):
  if p:
   tt+=1
   if p==1: sc+=MV[i];mt+=100
   elif p==-1: sc-=MV[31-i];mt-=100
   elif p==2: sc+=KV[i];mt+=185
   else: sc-=KV[i];mt-=185
 return (sc+mt*(24-tt)//80)*s
TT={};ND=0;LM=24000;ST=0
def ordm(b,ms,s,tm=None):
 def sc(m):
  v=100000*(m==tm)
  for a,c in zip(m,m[1:]):
   if abs(c//4-a//4)==2: q=b[MD[a*32+c]];v+=1000+(185 if abs(q)==2 else 100)
  v+=700*(abs(b[m[0]])==1 and m[-1]//4==(7 if s>0 else 0))
  return -v
 return sorted(ms,key=sc)
def search(b,s,d,al,be,nc,ply):
 global ND,ST
 ND+=1
 if ND>LM: ST=1;return ev(b,s)
 if nc>=40: return 0
 ms=gen(b,s)
 if not ms: return -100000+ply
 capm=abs(ms[0][1]//4-ms[0][0]//4)==2
 if d<=0 and not capm: return ev(b,s)
 k=(tuple(b),s,nc,ply) if d>=2 else None;tm=None;e=TT.get(k) if k else None
 if e: tm=e[3]
 if e and e[0]>=d:
  if e[2]==0: return e[1]
  if e[2]==1: al=max(al,e[1])
  else: be=min(be,e[1])
  if al>=be: return e[1]
 ms=ordm(b,ms,s,tm);best=-10**9;bm=None;a0=al
 for j,m in enumerate(ms):
  nb,nn=app(b,m,s,nc)
  if j==0: v=-search(nb,-s,d-1,-be,-al,nn,ply+1)
  else:
   v=-search(nb,-s,d-1,-al-1,-al,nn,ply+1)
   if al<v<be: v=-search(nb,-s,d-1,-be,-al,nn,ply+1)
  if ST: return best if bm else ev(b,s)
  if v>best: best=v;bm=m
  if v>al: al=v
  if al>=be: break
 if k: TT[k]=(d,best,(best>=be)+2*(best<=a0),bm)
 return best
def root(b,s,nc,ms):
 global ND,ST,LM
 tot=sum(map(bool,b));LM=24000;td=7 if tot>14 else 8 if tot>8 else 10;best=ms[0]
 for d in (td,td-2):
  TT.clear();ND=0;ST=0;bs=-10**9;al=-10**9
  for m in ordm(b,ms,s):
   nb,nn=app(b,m,s,nc);v=-search(nb,-s,d-1,-10**9,-al,nn,1)
   if ST: break
   if v>bs: bs=v;best=m
   if v>al: al=v
  if not ST: break
 return best
def choose(g):
 ps=g['position'].split();b=['Ww.bB'.index(c)-2 for c in ps[0]];s=1 if ps[1]=='b' else -1;nc=int(ps[2])
 legal=g['legal_moves']
 ms=[[D[x[i:i+2]] for i in range(0,len(x),2)] for x in legal]
 if len(ms)==1: return legal[0]
 return ''.join(S[i] for i in root(b,s,nc,ms))
def post(p,o):
 r=U.Request(os.environ['MAKEFUN_ENV_URL']+p,data=json.dumps(o).encode(),headers={'Content-Type':'application/json'},method='POST')
 with U.urlopen(r,timeout=30) as x: return json.load(x)
def main():
 g=post('/game',{})
 while g.get('status')!='done':
  if g.get('status')=='your_move':
   m=choose(g)
   try: g=post('/move',{'game':g['game'],'move':m})
   except Exception:
    g=post('/game',{})
    if g.get('status')=='your_move': g=post('/move',{'game':g['game'],'move':g['legal_moves'][0]})
  else: g=post('/game',{})
if __name__=='__main__': main()
