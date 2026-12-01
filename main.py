import os,json,urllib.request as W
N=[];J=[];Q=[];V=[];K=[];BS=os.getenv("MAKEFUN_ENV_URL","").rstrip("/")
for i in range(32):
 r=i//4;f=(i%4)*2+(r&1);Q+=[chr(97+f)+str(r+1)];n=[];j=[]
 for dr,df in((1,-1),(1,1),(-1,-1),(-1,1)):
  a=r+dr;b=f+df;c=r+2*dr;d=f+2*df
  n+=[a*4+b//2 if 0<=a<8 and 0<=b<8 else -1];j+=[c*4+d//2 if 0<=c<8 and 0<=d<8 else -1]
 N+=[n];J+=[j];c=(0,0,3,5,5,3,0,0)[f];V+=[(2,4,7,11,16,24,40,0)[r]+c];K+=[min(r,7-r)*2+c]
def P(x):return x.bit_count()
def B(b):
 while b:
  x=b&-b;yield x.bit_length()-1;b^=x
def G(o,s):
 mi=s*2;ki=mi+1;ei=2-mi;fw=(2*s,2*s+1);pr=7-7*s;cp=[]
 def D(p,kg,q,path,cs,cv):
  fd=False;oc=sum(q);en=q[ei]+q[ei+1]
  for dr in(0,1,2,3)if kg else fw:
   m=N[p][dr];l=J[p][dr]
   if l<0 or not(en>>m)&1 or(oc>>l)&1:continue
   fd=True;nq=q[:];v=135-35*(nq[ei]>>m&1);nq[ei]&=~(1<<m);nq[ei+1]&=~(1<<m);oi=mi+kg;nq[oi]^=1<<p;nq[oi]|=1<<l
   np=path+(l,);nc=cs+(m,);nv=cv+v
   if not kg and l//4==pr:cp.append((np,nc,1,nv))
   elif not D(l,kg,nq,np,nc,nv):cp.append((np,nc,0,nv))
  return fd
 st=[];oc=sum(o)
 for bb,kg in((o[mi],0),(o[ki],1)):
  for i in B(bb):
   D(i,kg,list(o),(i,),(),0)
   for x in(0,1,2,3)if kg else fw:
    t=N[i][x]
    if t>=0 and not(oc>>t)&1:st.append(((i,t),(),not kg and t//4==pr,0))
 return cp if cp else st
def A(o,s,mv):
 p,cs,pr,_=mv;q=list(o);mi=s*2;ki=mi+1;ei=2-mi;fr=p[0];to=p[-1]
 if(q[mi]>>fr)&1:q[mi]^=1<<fr;q[mi+pr]|=1<<to
 else:q[ki]^=1<<fr;q[ki]|=1<<to
 for x in cs:q[ei]&=~(1<<x);q[ei+1]&=~(1<<x)
 return tuple(q)
def E(o):
 a,b,c,d=o;mt=100*(P(a)-P(c))+135*(P(b)-P(d))
 sc=mt+sum(V[i]for i in B(a))-sum(V[(7-i//4)*4+i%4]for i in B(c))+sum(K[i]for i in B(b))-sum(K[i]for i in B(d))
 return sc+mt//4 if sum(map(P,o))<=10 else sc
TT={};H=[];ND=BG=US=MD=0;GT=24;IN=10**6
class Ab(Exception):pass
def O(ms,tm):return sorted(ms,key=lambda m:(m[0]!=tm,-(m[3]+50*m[2]),-H[m[0][0]][m[0][-1]]))
def S(o,s,dep,al,be,ply,ncp,tp):
 global ND
 ND+=1
 if ND>BG:raise Ab()
 if ncp>=40:return 0,None
 k=o,s,ncp,tp;e=TT.get(k);tm=None
 if e:
  ed,ef,es,em=e;tm=em
  if ed>=dep and(ef==0 or(ef==1 and es>=be)or(ef==2 and es<=al)):return es,em
 ms=G(o,s)
 if not ms:return ply-10**5,None
 if tp>=400:return 0,None
 fc=bool(ms[0][1])
 if dep<=0 and not fc:return(1-2*s)*E(o),None
 ms=O(ms,tm);best=-IN;bmv=None;a0=al
 for mv in ms:
  sc=-S(A(o,s,mv),1-s,dep-1+fc,-be,-al,ply+1,0 if mv[1]else ncp+1,tp+1)[0]
  if sc>best:best=sc;bmv=mv[0]
  if sc>al:al=sc
  if al>=be:
   if not mv[1]:H[mv[0][0]][mv[0][-1]]+=dep*dep
   break
 TT[k]=(dep,2 if best<=a0 else(1 if best>=be else 0),best,bmv);return best,bmv
def C(o,s,ncp,tp,bud):
 global ND,BG,H
 ms=G(o,s)
 if len(ms)<2:return ms[0]if ms else None
 ND=0;BG=bud;H=[[0]*32 for _ in range(32)];best=O(ms,0)[0]
 if len(TT)>2e5:TT.clear()
 try:
  for dep in range(1,40):
   sc,bm=S(o,s,dep,-IN,IN,0,ncp,tp);best=[m for m in ms if m[0]==bm][0]
   if sc>99000:break
 except Ab:pass
 return best
def U(o):
 t=sum(map(P,o));base=(34000,24000,16000,10000)[(t>=8)+(t>=14)+(t>=20)];avg=(7500000-US)/max(1,GT*38-MD)
 return min(32000,max(600,min(base,int(avg*2.6))))
def R(ps):
 q=ps.split();o=[0,0,0,0]
 for i,ch in enumerate(q[0]):
  if ch in'bBwW':o['bBwW'.index(ch)]|=1<<i
 return tuple(o),q[1]!='b',int(q[2])
def T(p,obj):
 with W.urlopen(W.Request(BS+p,data=json.dumps(obj).encode(),headers={'Content-Type':'application/json'}))as r:return json.load(r)
if __name__=="__main__":
 st={}
 while True:
  sg=st.get("status");lg=st.get("legal_moves")or[]
  if sg=="done":break
  if sg=="over"or not lg:st=T("/game",{});continue
  GT=st.get("games")or GT;o,s,ncp=R(st["position"]);tp=st.get("plies")or 0
  if len(lg)==1:ch=lg[0]
  else:
   mv=C(o,s,ncp,tp,U(o));US+=ND;MD+=1;ch="".join(Q[i]for i in mv[0])if mv else lg[0]
   if ch not in lg:
    mp={"".join(Q[i]for i in m[0]):m for m in G(o,s)};ch=max(lg,key=lambda ls:(1-2*s)*E(A(o,s,mp[ls]))if ls in mp else -IN)
  st=T("/move",{"game":st.get("game"),"move":ch})
