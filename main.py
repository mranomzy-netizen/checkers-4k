import json,os,sys,time,urllib.request as u
E=os.environ.get("MAKEFUN_ENV_URL")or sys.exit("MAKEFUN_ENV_URL not set")
def P(p,b):
 r=u.Request(E+p,data=json.dumps(b).encode(),headers={"content-type":"application/json"})
 try:return json.load(u.urlopen(r))
 except u.HTTPError as e:sys.exit(f"{p}: HTTP {e.code} {e.read().decode()}")
S=[-1]*128;J=[-1]*128
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1)
 for d,(dr,df)in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  r1=r+dr;f1=f+df
  if 0<=r1<8 and 0<=f1<8:S[s*4+d]=r1*4+(f1>>1)
  r2=r1+dr;f2=f1+df
  if 0<=r2<8 and 0<=f2<8:J[s*4+d]=r2*4+(f2>>1)
C=[0]*32;K=[0]*32
for s in range(32):
 r=s>>2;f=(s&3)*2+(r&1);m=0
 if 2<=r<=5 and 2<=f<=5:m+=3
 if f in(0,7):m-=1
 if r==0:m+=8 if f in(2,6)else 4 if f==4 else 0
 C[s]=m;K[s]=3*(min(f,7-f)+min(r,7-r))-6
I=1e5;L=8e3;T=time.time;D=0
def b(p):
 t=p.split();B=W=Kk=0
 for s,ch in enumerate(t[0]):
  if ch in"bB":B|=1<<s
  if ch in"BW":Kk|=1<<s
  if ch in"wW":W|=1<<s
 return B,W,Kk,t[1]=="w",int(t[2]),0
def h(B,W,Kk,s):
 c=0
 for X,Y,v in[(B,W,1),(W,B,-1)]:
  for x,m in[(X&~Kk,100),(X&Kk,130)]:
   while x:s_=(x&-x).bit_length()-1;x&=x-1;c+=v*m
 pc=bin(B|W).count("1")
 if pc<12:c=c*(12-pc)//6
 for X,v in[(B&~Kk,C),(B&Kk,K)]:
  while X:s_=(X&-X).bit_length()-1;X&=X-1;c+=v[s_]
 for X,v in[(W&~Kk,C),(W&Kk,K)]:
  while X:s_=(X&-X).bit_length()-1;X&=X-1;c-=v[31-s_]
 if pc<8:
  for X,v in[(B&Kk,1),(W&Kk,-1)]:
   while X:s_=(X&-X).bit_length()-1;X&=X-1;r=s_>>2;f=(s_&3)*2+(r&1);c+=v*(12-min(f,7-f)-min(r,7-r))
 b=B|W
 for X,v in[(B&~Kk&-b>>4,10),(W&~Kk&-b<<4,-10)]:
  while X:s_=(X&-X).bit_length()-1;X&=X-1;c+=v
 return c if s else -c
def M(B,W,Kk,m,s):
 f=m>>6;l=m&63;c=0
 if abs(l-f)>5:
  for d in 0,1,2,3:
   if J[f*4+d]==l:c=1<<S[f*4+d];break
 if s:W=(W&~(1<<f))|1<<l;B&=~c
 else:B=(B&~(1<<f))|1<<l;W&=~c
 if Kk>>f&1:Kk=(Kk&~(1<<f))|1<<l
 elif s and l<4:Kk|=1<<l
 elif not s and l>=28:Kk|=1<<l
 return B,W,Kk
def g(B,W,Kk,s):
 U=W if s else B;t=B if s else W;k=Kk;j=[]
 def z(p,k_,o,ob,ow,ok,os,c):
  d_=range(4)if k_ else range(2,4)if o else range(2)
  for d__ in d_:
   l=J[p*4+d__];m_=S[p*4+d__]
   if l!=-1 and not(ob>>l&1)and not(ow>>l&1)and(os>>m_&1):
    c.append(l)
    nb,nw,nk=M(ob,ow,ok,p<<6|l,s)
    if(s and l<4)or(not s and l>=28):j.append(c[:])
    else:
     l0=len(j)
     z(l,k_,o,nb,nw,nk,os&~(1<<m_),c)
     if len(j)==l0:j.append(c[:])
    c.pop()
 for p in range(32):
  if U>>p&1:
   nb,nw,nk=B,W,Kk
   if s:nw&=~(1<<p)
   else:nb&=~(1<<p)
   z(p,k>>p&1,s,nb,nw,nk,t,[p])
 if j:return j
 O=B|W;m=[]
 for p in range(32):
  if U>>p&1:
   k_=k>>p&1;d_=range(4)if k_ else range(2,4)if s else range(2)
   for d__ in d_:
    l=S[p*4+d__]
    if l!=-1 and not(O>>l&1):m.append([p,l])
 m.sort(key=lambda x:(0 if x[-1]<4 and s or x[-1]>=28 and not s else 1,0))
 return j+m
def sr(B,W,Kk,S,d,a,b_):
 global N
 mv=g(B,W,Kk,S)
 if not mv:return -I,[]
 if N>=L or T()>D:return h(B,W,Kk,S),mv[0]
 N+=1
 if d<=0:return h(B,W,Kk,S),mv[0]
 b=mv[0];v=-I
 for m in mv:
  nb,nw,nk=B,W,Kk
  for i in range(len(m)-1):nb,nw,nk=M(nb,nw,nk,m[i]<<6|m[i+1],S)
  x,_=sr(nb,nw,nk,not S,d-1,-b_,-a);x=-x
  if x>v:v=x;b=m
  if v>a:a=v
  if a>=b_:break
 return v,b
F="abcdefgh"
while 1:
 g_=P("/game",{})
 if g_["status"]=="done":break
 while g_["status"]=="your_move":
  B,W,Kk,s,_,_=b(g_["position"]);D=T()+8.5;bm=[];N=0
  for d in range(1,5):
   N=0;_,m=sr(B,W,Kk,s,d,-I,I)
   if m:bm=m
   if T()>D:break
  if not bm:
   mv=g(B,W,Kk,s)
   if mv:bm=mv[0]
  ms=''.join(F[((x%4)*2+(x//4%2))]+str(x//4+1)for x in bm)
  if not ms:import sys;sys.exit("empty ms")
  for lv in g_["legal_moves"]:
   if lv.startswith(ms):ms=lv;break
  else:ms=g_["legal_moves"][0]
  g_=P("/move",{"game":g_["game"],"move":ms})
 print(f"game {g_['game']}: {g_['outcome']} by {g_['reason']}",file=sys.stderr)
print(f"done: {g_.get('wins')} won, {g_.get('draws')} drawn, {g_.get('losses')} lost",file=sys.stderr)