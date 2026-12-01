import json,os,urllib.request as u
E=os.environ["MAKEFUN_ENV_URL"]
B=15000;KV=200;MT=100000;N=L=0;TT={};KI={};HI=[0]*2048
SQ=[("acegbdfh"[i//4%2*4+i%4])+str(i//4+1) for i in range(32)]
ST=[-1]*128;JM=ST[:]
MP=[];KP=[]
for q in range(32):
 r=q//4;f=(q%4)*2+(r&1)
 for d,(a,b) in enumerate(((1,-1),(1,1),(-1,-1),(-1,1))):
  x,y=r+a,f+b
  if 0<=x<8 and 0<=y<8:
   ST[q*4+d]=x*4+y//2;x+=a;y+=b
   if 0<=x<8 and 0<=y<8:JM[q*4+d]=x*4+y//2
 m=(0,0,2,4,7,11,16,0)[r]
 if 1<r<6 and 1<f<6:m+=3
 if f%7==0:m-=1
 if r<1:m+=8 if f in(2,6)else 4 if f==4 else 0
 MP.append(m);KP.append(3*(min(f,7-f)+min(r,7-r))-6)
CR=(15<<28,15)
DR=((0,1),(2,3),(0,1,2,3))
def J(c,kg,o,th,t,p,n,O,sd):
 a=0
 for d in DR[2 if kg else sd]:
  md=ST[c*4+d];ld=JM[c*4+d]
  if ld>=0 and not o>>ld&1 and md>=0 and th>>md&1:
   a=1;t2=t|1<<md;p2=p|ld<<5*(n+1)
   if not kg and CR[sd]>>ld&1:O.append((p2,t2))
   else:J(ld,kg,o&~(1<<md),th&~(1<<md),t2,p2,n+1,O,sd)
 if not a and t:O.append((p,t))
def G(b,w,k,s):
 us=(b,w)[s];th=(w,b)[s];o=b|w;O=[];m=us
 while m:
  l=m&-m;q=l.bit_length()-1;m^=l;J(q,(k>>q)&1,o&~l,th,0,q,0,O,s)
 if O:
  D={}
  for p,c in O:D[p&31,(p>>5*c.bit_count())&31,c]=(p,c)
  return list(D.values()),1
 m=us
 while m:
  l=m&-m;q=l.bit_length()-1;m^=l
  for d in DR[2 if(k>>q)&1 else s]:
   t=ST[q*4+d]
   if t>=0 and not o>>t&1:O.append((q|t<<5,0))
 return O,0
def V(b,w,k,s):
 a=p=0
 for m,sg in((b,1),(w,-1)):
  while m:
   q=(m&-m).bit_length()-1;m&=m-1
   if(k>>q)&1:a+=sg*KV;p+=sg*KP[q if sg>0 else 31-q]
   else:a+=sg*100;p+=sg*MP[q if sg>0 else 31-q]
 n=(b|w).bit_count()
 return(a+p+a*(24-n)//96)*(1 if s==0 else-1)
def MK(b,w,k,s,p,c):
 n=c.bit_count()or 1;f=p&31;t=(p>>5*n)&31;u=1<<f;v=1<<t
 wk=(k>>f)&1;nk=(k&~c)&~u
 if wk or(CR[s]>>t&1):nk|=v
 return((b&~u)|v,w&~c,nk)if s==0 else(b&~c,(w&~u)|v,nk)
def OR(ms,pl,tm,s):
 R=[];k0,k1=KI.get(pl,(0,0))
 for p,c in ms:
  n=c.bit_count()or 1;f=p&31;t=(p>>5*n)&31
  if tm and p==tm[0] and c==tm[1]:v=600000
  elif c:v=500000+c.bit_count()*100
  elif CR[s]>>t&1:v=400000
  elif(p,c)in(k0,k1):v=300001+((p,c)==k0)
  else:v=HI[s*1024+f*32+t]
  R.append((-v,p,c))
 return[(p,c) for _,p,c in sorted(R)]
def S(b,w,k,s,q,d,a,be,pl):
 global N
 N+=1
 if N>=L:return 0
 if q>=40:return 0
 ms,cp=G(b,w,k,s)
 if not ms:return-MT+pl
 if d<=0 and not cp:return V(b,w,k,s)
 d=max(d,0)
 y=(b,w,k,s,q);e=TT.get(y);tm=None
 if e and e[0]>=d:
  v=e[1]+(-pl if e[1]>MT-200 else pl if e[1]<-MT+200 else 0)
  if e[2]==1 or e[2]==2 and v>=be or e[2]==3 and v<=a:return v
  tm=e[3]
 od=OR(ms,pl,tm,s);a0=a;bs=-MT-1;bm=od[0]
 for p,c in od:
  nb,nw,nk=MK(b,w,k,s,p,c)
  v=-S(nb,nw,nk,s^1,0 if c else q+1,d-1,-be,-a,pl+1)
  if N>=L:return 0
  if v>bs:bs=v;bm=(p,c)
  if v>a:a=v
  if a>=be:
   if not c:
    z=KI.setdefault(pl,[0,0])
    if z[0]!=(p,c):z[1]=z[0];z[0]=(p,c)
    HI[s*1024+(p&31)*32+(p>>5)&31]+=d*d+1
   break
 fl=3 if bs<=a0 else(2 if bs>=be else 1)
 TT[y]=(d,bs+(pl if bs>MT-200 else-pl if bs<-MT+200 else 0),fl,bm);return bs
def R(b,w,k,s,q):
 global N,L
 ms,_=G(b,w,k,s)
 if len(ms)==1:return ms[0]
 N=0;L=B;od=ms;bs=od[0]
 for d in range(40):
  al=-MT-1;sc=[]
  for p,c in od:
   nb,nw,nk=MK(b,w,k,s,p,c)
   v=-S(nb,nw,nk,s^1,0 if c else q+1,d,-MT-1,-al,1)
   if N>=L:break
   sc.append((v,p,c))
   if v>al:al=v
  if N>=L:break
  od=[(p,c) for _,p,c in sorted(sc,reverse=True)];bs=od[0]
  if sc[0][0]>=MT-200:break
 return bs
def PP(p):
 t,sd,q=p.split();b=w=k=0
 for i,ch in enumerate(t):
  if ch!='.':
   m=1<<i
   if ch in'bB':b|=m
   else:w|=m
   if ch.isupper():k|=m
 return b,w,k,sd=='w',int(q)
def TX(p,c):return"".join(SQ[(p>>5*i)&31]for i in range((c.bit_count()or 1)+1))
def PO(pa,y={}):
 try:
  with u.urlopen(u.Request(E+pa,json.dumps(y).encode()))as z:return json.load(z)
 except Exception as e:
  if getattr(e,"code",0)==400:return None
  raise
while(g:=PO("/game"))["status"]!="done":
 while g["status"]=="your_move":
  b,w,k,s,q=PP(g["position"]);mv=R(b,w,k,s,q);t=TX(*mv);lm=g["legal_moves"]
  if t not in lm:t=lm[0]
  h=PO("/move",{"game":g["game"],"move":t})
  if h is None:
   h=PO("/move",{"game":g["game"],"move":lm[0]})
  g=h
