import os,json,urllib.request as U
E=os.getenv('MAKEFUN_ENV_URL','http://store:8080').rstrip('/')
D=[(-1,1),(1,1),(-1,-1),(1,-1)];N=[];J=[]
for i in range(32):
 y=i//4;x=2*(i%4)+(y&1);n=[];j=[]
 for dx,dy in D:
  a=x+dx;b=y+dy;n.append(b*4+a//2 if 0<=a<8 and 0<=b<8 else-1);a=x+2*dx;b=y+2*dy;j.append(((y+dy)*4+(x+dx)//2,b*4+a//2) if 0<=a<8 and 0<=b<8 else(-1,-1))
 N.append(n);J.append(j)
P=[0]*32;K=[0]*32
for i in range(32):
 y=i//4;x=2*(i%4)+(y&1);c=3-abs(2*x-7)//2;P[i]=100+(0,3,6,10,15,22,32,0)[y]+2*c+(2 if y==0 else 0);K[i]=4*c
def B(b):
 while b:
  l=b&-b;yield l.bit_length()-1;b^=l
def G(s):
 bm,bk,wm,wk,t,nc=s;py=7 if t>0 else 0;mi=0 if t>0 else 2;ki=mi+1;oi=2-mi;ok=oi+1;occ=bm|bk|wm|wk;cap=[];own=(bm|bk) if t>0 else(wm|wk);kb=bk if t>0 else wk;dr=(0,1) if t>0 else(2,3)
 def rec(nb,pos,path,val,king):
  occ=nb[0]|nb[1]|nb[2]|nb[3];opp=nb[oi]|nb[ok]
  for d in(range(4) if king else dr):
   mid,land=J[pos][d]
   if land>=0 and(opp>>mid)&1 and not(occ>>land)&1:
    n2=nb[:];v=260 if(nb[ok]>>mid)&1 else 100;n2[ok if v==260 else oi]&=~(1<<mid);pi=ki if king else mi;n2[pi]&=~(1<<pos);n2[pi]|=1<<land;np=path+(land,)
    if not king and land//4==py:n2[mi]&=~(1<<land);n2[ki]|=1<<land;cap.append((np,tuple(n2),val+v+50,1))
    else:
     z=len(cap);rec(n2,land,np,val+v,king)
     if len(cap)==z:cap.append((np,tuple(n2),val+v,1))
 for i in B(own):rec([bm,bk,wm,wk],i,(i,),0,1 if(kb>>i)&1 else 0)
 if cap:return cap
 mv=[]
 for i in B(own):
  king=1 if(kb>>i)&1 else 0
  for d in(range(4) if king else dr):
   j=N[i][d]
   if j>=0 and not(occ>>j)&1:
    nb=[bm,bk,wm,wk];pr=not king and j//4==py;pi=ki if king else mi;nb[pi]&=~(1<<i);nb[ki if pr else pi]|=1<<j;mv.append(((i,j),tuple(nb),50 if pr else 0,0))
 return mv
def A(s,m):
 b=m[1];return(b[0],b[1],b[2],b[3],-s[4],0 if m[3] else s[5]+1)
def V(s):
 bm,bk,wm,wk,t,nc=s;kv=240+6*max(0,14-(bm|bk|wm|wk).bit_count());z=3*t
 for i in B(bm|bk):z+=kv+K[i] if bk>>i&1 else P[i]
 for i in B(wm|wk):z-=kv+K[i] if wk>>i&1 else P[(7-i//4)*4+3-i%4]
 return z
TT={};ND=[0];BD=[7000];INF=10**9
def S(s,d,a,b,ply):
 ND[0]+=1
 if ND[0]>BD[0]:raise ValueError
 if s[5]>=40:return 0
 ms=G(s)
 if not ms:return-100000+ply
 if d<=0 and not ms[0][3]:return V(s)*s[4]
 ent=TT.get(s) if d>0 else None
 if ent and ent[0]>=d:
  v=ent[1]
  if ent[2]==0 or(ent[2]==1 and v>=b)or(ent[2]==2 and v<=a):return v
 ms.sort(key=lambda m:(-m[2]-(1000 if ent and m[0]==ent[3] else 0),m[0]));best=-INF;bp=None;a0=a
 for m in ms:
  v=-S(A(s,m),d-1,-b,-a,ply+1)
  if v>best:best,bp=v,m[0]
  if v>a:a=v
  if a>=b:break
 if d>0:TT[s]=(d,best,1 if best>=b else 2 if best<=a0 else 0,bp)
 return best
def T(p):return''.join(chr(97+2*(i%4)+(i//4&1))+str(i//4+1) for i in p)
def C(s,legal):
 ms=G(s);L=set(legal or[]);cand=[m for m in ms if not L or T(m[0]) in L]
 if not cand:return legal[0]
 if len(cand)==1:return T(cand[0][0])
 tot=(s[0]|s[1]|s[2]|s[3]).bit_count();BD[0]=26000 if tot<=8 else 15000 if tot<=16 else 11000
 cand.sort(key=lambda m:(-m[2],m[0]));best=cand[0];ND[0]=0
 for d in range(1,40):
  cur=None;curv=-INF;a=-INF
  try:
   for m in cand:
    v=-S(A(s,m),d-1,-INF,-a,1)
    if v>curv:curv,cur=v,m
    if v>a:a=v
  except ValueError:break
  if cur:best=cur
  cand.sort(key=lambda m:(m[0]!=best[0],-m[2],m[0]))
 return T(best[0])
def Z(pos):
 q=pos.split();nb=[0,0,0,0]
 for i,ch in enumerate(q[0]):
  if ch!='.':nb['bBwW'.index(ch)]|=1<<i
 return(nb[0],nb[1],nb[2],nb[3],1 if q[1]=='b' else-1,int(q[2]))
def O(p,o):
 r=U.Request(E+p,data=json.dumps(o).encode(),headers={'Content-Type':'application/json'})
 with U.urlopen(r,timeout=30) as z:return json.load(z)
def main():
 while 1:
  g=O('/game',{})
  if g.get('status')=='done':return
  while g.get('status')=='your_move':
   try:g=O('/move',{'game':g['game'],'move':C(Z(g['position']),g.get('legal_moves'))})
   except Exception:
    g=O('/game',{})
    if g.get('status')=='your_move':g=O('/move',{'game':g['game'],'move':g['legal_moves'][0]})
if __name__=='__main__':main()
