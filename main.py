import json,os,sys,urllib.request as R
E=os.environ["MAKEFUN_ENV_URL"]
def P(p,b):
 try:return json.load(R.urlopen(R.Request(E+p,json.dumps(b).encode(),{"content-type":"application/json"})))
 except Exception as e:sys.exit(repr(e))
NB=[];JP=[];JM={};FB=[[],[]];T=[];K=[]
for i in range(32):
 r=i>>2;x=2*(i&3)+(r&1);nb=[];jp=[]
 for y in(r-1,r+1):
  if-1<y<8:
   for z in(x-1,x+1):
    if-1<z<8:
     n=y*4+((z-(y&1))>>1);nb+=[n];Y=2*r-y;Z=2*x-z
     if-1<Y<8 and-1<Z<8:jp+=[(n,Y*4+((Z-(Y&1))>>1))]
 NB+=[nb];JP+=[jp];FB[0]+=[[n for n in nb if n>i]][0];FB[1]+=[[n for n in nb if n<i]][0]
 T+=[3*r+(3 if 0<x<7 else 0)+(5 if r==0 else 0)];K+=[2*min(r,7-r)+2*min(x,7-x)]
 for n,l in jp:JM[i,l]=n
TM=[T[31-i]for i in range(32)]
PC=int.bit_count
def V(t,m):
 s=0
 while m:b=m&-m;m^=b;s+=t[b.bit_length()-1]
 return s
def JR(q,ik,oc,e,sq,cs,o,s):
 g=0
 for n,l in JP[q]:
  if(e>>n)&1 and not(oc>>l)&1:
   g=1
   if not ik and(l>27 if s<1 else l<4):o+=[(sq+(l,),cs+(n,))]
   else:JR(l,ik,oc,e&~(1<<n),sq+(l,),cs+(n,),o,s)
 if not g and cs:o+=[(sq,cs)]
def G(t,s):
 bm,bk,wm,wk=t[0],t[1],t[2],t[3]
 if s<1:m,k,e=bm,bk,wm|wk
 else:m,k,e=wm,wk,bm|bk
 oc=m|k|e;o=[];x=m
 while x:b=x&-x;x^=b;q=b.bit_length()-1;JR(q,0,oc,e,(q,),(),o,s)
 x=k
 while x:b=x&-x;x^=b;q=b.bit_length()-1;JR(q,1,oc,e,(q,),(),o,s)
 if o:return o
 F=FB[s];x=m
 while x:
  b=x&-x;x^=b;q=b.bit_length()-1
  for n in F[q]:
   if not(oc>>n)&1:o+=[((q,n),())]
 x=k
 while x:
  b=x&-x;x^=b;q=b.bit_length()-1
  for n in NB[q]:
   if not(oc>>n)&1:o+=[((q,n),())]
 return o
def A(t,s,mv):
 p,c=mv;bm,bk,wm,wk,nc=t
 for n in c:
  b=1<<n;bm&=~b;bk&=~b;wm&=~b;wk&=~b
 q=p[0];l=p[-1];y=1<<l;x=1<<q;ik=(bk if s<1 else wk)>>q&1
 bm&=~x;bk&=~x;wm&=~x;wk&=~x
 if s<1:
  if ik or l>27:bk|=y
  else:bm|=y
 else:
  if ik or l<4:wk|=y
  else:wm|=y
 return(bm,bk,wm,wk,0)if c else(bm,bk,wm,wk,nc+1)
def EV(t,s):
 bm,bk,wm,wk,nc=t
 mb=PC(bm);kb=PC(bk);mw=PC(wm);kw=PC(wk)
 d=100*(mb-mw)+145*(kb-kw);p=mb+kb-mw-kw
 if p:d+=(2 if p>0 else-2)*(24-mb-kb-mw-kw)
 d+=V(T,bm)+V(K,bk)-V(TM,wm)-V(K,wk)
 if p and nc>20:d+=(4 if p<0 else-4)*(nc-20)
 return d if s<1 else-d
X=Exception
TT={};NT=0;LIM=0
def S(t,s,d,a,b):
 global NT
 if t[4]>39:return 0
 mv=G(t,s)
 if not mv:return-99999-d
 if d<1:
  if not mv[0][1]or d<-8:return EV(t,s)
  d=0
 k=(t,s);e=TT.get(k);pb=None
 if e and e[0]>=d:
  if e[1]==0:return e[2]
  if e[1]==1:
   if e[2]>a:a=e[2]
  elif e[2]<b:b=e[2]
  if a>=b:return e[2]
  pb=e[3]
 NT+=1
 if not(NT&127)and NT>LIM:raise X
 a0=a;bs=-999999;bt=None
 if pb in mv:mv=[pb]+[x for x in mv if x!=pb]
 elif mv[0][1]:mv.sort(key=lambda z:-len(z[1]))
 for m in mv:
  v=-S(A(t,s,m),s^1,d-1,-b,-a)
  if v>bs:bs=v;bt=m
  if v>a:a=v
  if a>=b:break
 if d>0:
  if len(TT)>100000:TT.clear()
  TT[k]=(d,2 if bs<=a0 else(1 if bs>=b else 0),bs,bt)
 return bs
def TH(t,s,mv,lim):
 global NT,LIM
 NT=0;LIM=lim;bs=mv[0]
 if len(mv)<2:return bs
 try:
  for d in range(1,30):
   a=-999999;cu=None
   for m in mv:
    v=-S(A(t,s,m),s^1,d-1,-999999,-a)
    if v>a:a=v;cu=m
   bs=cu;mv=[cu]+[x for x in mv if x!=cu]
   if a>90000:break
 except X:pass
 return bs
def PAR(p):
 f=p.split();bm=bk=wm=wk=0
 for i,c in enumerate(f[0]):
  b=1<<i
  if c=="b":bm|=b
  elif c=="B":bk|=b
  elif c=="w":wm|=b
  elif c=="W":wk|=b
 return(bm,bk,wm,wk,int(f[2])),f[1]=="w"
def NM(i):return chr(97+2*(i&3)+((i>>2)&1))+str((i>>2)+1)
def UN(q):
 f=ord(q[0])-97;r=int(q[1])-1
 return r*4+((f-(r&1))>>1)
def PM(m):
 p=[UN(m[i:i+2])for i in range(0,len(m),2)];c=[]
 for i in range(len(p)-1):
  n=JM.get((p[i],p[i+1]))
  if n is not None:c+=[n]
 return tuple(p),tuple(c)
U=0
g=P("/game",{})
while g["status"]!="done":
 while g["status"]=="your_move":
  t,s=PAR(g["position"]);mv=[PM(m)for m in g["legal_moves"]]
  b=TH(t,s,mv,max(400,min(15000,(7000000-U)//500)))
  U+=NT
  g=P("/move",{"game":g["game"],"move":''.join(NM(i)for i in b[0])})
 g=P("/game",{})
