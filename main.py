import http.client as hc,json,os
def nb(q,d):
 r,f=q>>2,((q&3)<<1)|(q>>2&1);dr,df=1-2*(d>1),2*(d&1)-1;r1,f1=r+dr,f+df
 return r1*4+f1//2 if 0<=r1<8 and 0<=f1<8 else-1
S=[[nb(q,d)for d in range(4)]for q in range(32)]
J=[[nb(S[q][d],d)if S[q][d]>=0 else-1 for d in range(4)]for q in range(32)]
P="21122332344345544664677689980000"
Q="01101221133123322332133112210110"
D=[(0,1),(2,3),range(4)];M=2**32-1;I=10**9;NB=13000;LIM=0;bl=int.bit_length
T={};H={};n=0
class X(Exception):0
def mb(b,i,f,t,c,w):
 b^=1<<(32*i+f);b^=1<<(32*(i+w)+t)
 if c>=0:
  z=(2,0)[i>1]
  for j in z,z+1:
   if b>>32*j+c&1:b^=1<<(32*j+c);break
 return b
def df(b,s,q,k,p,v,o):
 i=s*2+k;oc=(b|b>>32|b>>64|b>>96)&M
 fo=(b>>64|b>>96)&M if s<1 else(b|b>>32)&M
 sq=S[q];jq=J[q]
 for d in D[2 if k else s]:
  m=sq[d];l=jq[d]
  if l<0 or not fo>>m&1 or oc>>l&1:continue
  cv=3 if b>>32*(3-2*s)+m&1 else 1
  w=not k and(l>=28 if s<1 else l<4)
  z=mb(b,i,q,l,m,w)
  if w:o.append((p+(l,),z,v+cv))
  else:
   y=len(o);df(z,s,l,k,p+(l,),v+cv,o)
   if len(o)==y:o.append((p+(l,),z,v+cv))
def gc(b,s):
 o=[]
 for k in(0,1):
  x=b>>32*(s*2+k)&M
  while x:
   l=x&-x;q=bl(l)-1;df(b,s,q,k,(q,),0,o);x^=l
 return o
def gq(b,s):
 o=[];oc=(b|b>>32|b>>64|b>>96)&M
 for k in(0,1):
  i=s*2+k;x=b>>32*i&M
  while x:
   l=x&-x;q=bl(l)-1;x^=l;sq=S[q]
   for d in D[2 if k else s]:
    t=sq[d]
    if t>=0 and not oc>>t&1:o.append(((q,t),mb(b,i,q,t,-1,not k and(t>=28 if s<1 else t<4)),0))
 return o
def hm(b,s):
 oc=(b|b>>32|b>>64|b>>96)&M
 fo=(b>>64|b>>96)&M if s<1 else(b|b>>32)&M
 for k in(0,1):
  x=b>>32*(s*2+k)&M
  while x:
   l=x&-x;q=bl(l)-1;x^=l;sq=S[q];jq=J[q]
   for d in D[2 if k else s]:
    t=sq[d]
    if t>=0 and(not oc>>t&1 or(jq[d]>=0 and fo>>t&1 and not oc>>jq[d]&1)):return 1
 return 0
def ev(b,s):
 v=0
 for i,t,c in((0,P,100),(1,Q,160)):
  x=b>>32*i&M
  while x:l=x&-x;v+=c+4*int(t[bl(l)-1]);x^=l
 for i,t,c in((2,P,100),(3,Q,160)):
  x=b>>32*i&M
  while x:l=x&-x;q=bl(l)-1;v-=c+4*int(t[(28-(q&28))|(q&3)]);x^=l
 np=((b|b>>32|b>>64|b>>96)&M).bit_count();v+=v*(24-np)//24
 return v if s<1 else-v
def od(m,tm,cp,s):
 m.sort(key=lambda m:I if m[0]==tm else(10**7+m[2]*100+len(m[0])if cp else H.get((s,m[0]),0)),reverse=True)
def qs(b,s,a,be,pl,nc):
 global n;n+=1
 if n>LIM:raise X
 if nc>=40:return 0
 cp=gc(b,s)
 if not cp:return ev(b,s)if hm(b,s)else-100000+pl
 od(cp,None,1,s);v=-I
 for p,nb,cv in cp:
  w=-qs(nb,1-s,-be,-a,pl+1,0)
  if w>v:v=w
  if w>a:a=w
  if a>=be:break
 return v
def se(b,s,d,a,be,pl,nc):
 global n;n+=1
 if n>LIM:raise X
 if nc>=40:return 0
 if d<=0:return qs(b,s,a,be,pl,nc)
 k=b|(s<<128);e=T.get(k);tm=e[3]if e else None
 if e and e[0]>=d:
  v,fl=e[1],e[2]
  if fl==0:return v
  if fl==1:a=max(a,v)
  else:be=min(be,v)
  if a>=be:return v
 cp=gc(b,s);ms=cp if cp else gq(b,s)
 if not ms:return-100000+pl
 od(ms,tm,bool(cp),s)
 v=-I;A=a;fst=1;c=0 if cp else nc+1
 for p,nb,cv in ms:
  if fst:w=-se(nb,1-s,d-1,-be,-A,pl+1,c);fst=0
  else:
   w=-se(nb,1-s,d-1,-A-1,-A,pl+1,c)
   if A<w<be:w=-se(nb,1-s,d-1,-be,-A,pl+1,c)
  if w>v:v=w;bp=p
  if w>A:A=w
  if A>=be:
   if not cp:H[s,p]=H.get((s,p),0)+d*d
   break
 T[k]=(d,v,(v<=a)*2+(v>=be),bp)
 return v
def ch(b,s,nc):
 cp=gc(b,s);ms=cp if cp else gq(b,s)
 if len(ms)==1:return ms[0][0]
 global n,LIM;bp=ms[0][0];d=1;n=0
 while d<32 and n<3e4:
  LIM=n+NB
  try:
   a=-I;cur=bp;od(ms,bp,bool(cp),s)
   for p,nb,cv in ms:
    w=-se(nb,1-s,d-1,-I,-a,1,0 if cp else nc+1)
    if w>a:a=w;cur=p
   bp=cur
  except X:break
  d+=1
 return bp
def pa(pos):
 f=pos.split()
 b=sum(1<<(32*"bBwW".index(c)+i)for i,c in enumerate(f[0])if c!=".")
 return b,f[1]!="b",int(f[2])
u=os.environ["MAKEFUN_ENV_URL"].split(":");cn=hc.HTTPConnection(u[1][2:],int(u[2]))
def post(p,b):
 cn.request("POST",p,json.dumps(b));return json.loads(cn.getresponse().read())
while 1:
 g=post("/game",{})
 if g["status"]=="done":break
 while g["status"]=="your_move":
  b,s,nc=pa(g["position"]);lg=g["legal_moves"]
  mv=lg[0]if len(lg)<2 else"".join("abcdefgh"[((x&3)<<1)|((x>>2)&1)]+str((x>>2)+1)for x in ch(b,s,nc))
  if mv not in lg:mv=lg[0]
  g=post("/move",{"game":g["game"],"move":mv})