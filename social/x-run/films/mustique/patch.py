import shutil
src='/home/claude/bdgroves.github.io/grenadines/app.js'; p='site/grenadines/app.js'
s=open(src).read()
def one(a,b):
    global s
    assert s.count(a)==1,(s.count(a),a[:80]); s=s.replace(a,b)
# --- shared: fine detail helpers, desktop only
one("var COMMON = [\n'precision highp float;","var COMMON = [\n'#define HQ ' + (small ? 0 : 1),\n'precision highp float;")
one("float m=9.;id=0.;for(int y=-1;y<2;y++)for(int x=-1;x<2;x++){vec2 g=vec2(float(x),float(y));float a=h1(i+g);vec2 o=vec2(a,h1(i+g+7.7))*.8+.1;float d=length(g+o-f);if(d<m){m=d;id=a;}}return m;}'",
"float m=9.;id=0.;for(int y=-1;y<2;y++)for(int x=-1;x<2;x++){vec2 g=vec2(float(x),float(y));float a=h1(i+g);vec2 o=vec2(a,h1(i+g+7.7))*.8+.1;float d=length(g+o-f);if(d<m){m=d;id=a;}}return m;}',\n"
"// breaks up the soft 10 m satellite pixels: offsets in km\n"
"'vec2 warp(vec2 p){return vec2(texture2D(tN,p*13.).a+.45*texture2D(tN,p*47.+.2).a-.72,texture2D(tN,p*13.+.43).a+.45*texture2D(tN,p*47.+.71).a-.72)*.011;}',\n"
"'float ridge(vec2 p){return 1.-abs(texture2D(tN,p).a*2.-1.);}'")
# --- terrain
one("uniform sampler2D tC,tX;uniform vec4 uBox[5];uniform float uFar;varying vec3 vP,vN;","uniform sampler2D tC,tX;uniform vec4 uBox[5];uniform float uFar;uniform vec2 uWD;varying vec3 vP,vN;")
one("'vec3 al=pow(texture2D(tC,vUv).rgb,vec3(2.2));vec3 X=texture2D(tX,vUv).rgb;vec3 n=normalize(vN);float L=distance(vP,cameraPosition);float g=smoothstep(.35,.6,X.b);' +",
"""'float L=distance(vP,cameraPosition);vec2 uv=vUv;vec3 sat=texture2D(tC,uv).rgb;vec3 n=normalize(vN);float nd=0.;vec3 lo=sat;\\n#if HQ\\nnd=(1.-smoothstep(.7,3.4,L))*(1.-uFar);if(nd>0.){lo=texture2D(tC,vUv,3.2).rgb;float br=smoothstep(.42,.62,dot(lo,vec3(.3,.59,.11)));uv+=warp(vP.xz)/uWD*nd*(1.-.85*br);sat=texture2D(tC,uv).rgb;sat=clamp(sat+(sat-lo)*.45*nd,.02,1.);}\\n#endif\\n' +
'vec3 al=pow(sat,vec3(2.2));vec3 X=texture2D(tX,uv).rgb;float g=smoothstep(.35,.6,X.b);' +""")
one("al*=mix(1.,.78+.46*q,nf*(1.-g*.6));}' +",
"""al*=mix(1.,.78+.46*q,nf*(1.-g*.6));}\\n#if HQ\\nif(nd>0.){float bare=1.-g,slo=1.-normalize(vN).y,lum=dot(al,vec3(.3,.59,.11));vec3 fl=pow(lo,vec3(2.2));float fm=dot(fl,vec3(.3,.59,.11));float sand=bare*smoothstep(.20,.36,fm)*(1.-smoothstep(2.6,5.5,vH))*(1.-smoothstep(.04,.13,slo));float rock=clamp(bare*(1.-sand)*(smoothstep(.01,.10,slo)*.7+.95*(1.-smoothstep(9.,20.,vH))),0.,1.);float nn=nd*(1.-smoothstep(.25,1.6,L));' +
'al=mix(al,fl,sand*nd*.65);vec2 pr=mat2(.83,.56,-.56,.83)*vP.xz;vec2 e2=vec2(.0009,0.);\\n#define RK(q) (texture2D(tN,(q)*29.).a*.46+texture2D(tN,(q).yx*88.+.21).a*.32+texture2D(tN,(q)*213.+.4).a*.22)\\nfloat r0=RK(pr),rx=RK(pr+e2.xy),rz=RK(pr+e2.yx);n=normalize(n+vec3(r0-rx,0.,r0-rz)*5.*rock*nd);float ck=1.-smoothstep(.015,.07,abs(texture2D(tN,pr*17.+(r0-.5)*.05).a-.5));al*=mix(1.,mix(1.,.55,smoothstep(.10,.42,fm)),rock*nd);float bk=texture2D(tN,vP.xz*7.3).a;al*=mix(1.,mix(.40,1.42,smoothstep(.27,.74,r0*.8+bk*.2))*(1.-.38*ck),rock*nd);al=mix(al,vec3(dot(al,vec3(.3,.59,.11)))*vec3(1.02,.97,.90),rock*nd*.35);' +
'float bl=texture2D(tN,pr*23.).a*.45+texture2D(tN,vP.xz*67.).a*.33+texture2D(tN,pr*171.).a*.22;al*=mix(1.,.70+.56*bl,sand*nd);al*=mix(vec3(1.),vec3(.60,.55,.50),sand*nd*(1.-smoothstep(.25,1.3,vH+(bl-.5)*.7)));' +
'float g1=texture2D(tN,vP.xz*vec2(118.,96.)).a,g2=texture2D(tN,vP.xz*vec2(37.,44.)+.3).a;float gm=g1*.62+g2*.55;al*=mix(1.,.42+.98*gm,nn*(1.-sand)*(1.-rock));al=mix(al,al*vec3(1.18,1.03,.66),nn*(1.-sand)*(1.-rock)*smoothstep(.5,.85,g2)*.55);}\\n#endif\\n' +""")
one("{ tC: { value: a.tc }, tX: { value: a.tx }, uFar:","{ tC: { value: a.tc }, tX: { value: a.tx }, uWD: { value: new THREE.Vector2(a.w, a.d) }, uFar:")
# --- sea: ragged reef edges, sharper shallows, ripples and moving light on the bottom
one("void pick(sampler2D c,sampler2D x,vec4 b,inout vec3 col,inout float sd){vec2 u=bu(b);float w=bw(u,b);if(w>0.){col=mix(col,texture2D(c,u).rgb,w);",
    "vec2 wq;float wn;void pick(sampler2D c,sampler2D x,vec4 b,inout vec3 col,inout float sd){vec2 u=bu(b);float w=bw(u,b);if(w>0.){vec3 k=texture2D(c,u+wq/b.zw).rgb;if(wn>0.){vec3 lo=texture2D(c,u,3.2).rgb;k=clamp(k+(k-lo)*.9*wn,.01,1.);}col=mix(col,k,w);")
one("void main(){vec3 V=cameraPosition-vP;float L=length(V);V/=L;vec3 deep=","void main(){vec3 V=cameraPosition-vP;float L=length(V);V/=L;wq=vec2(0.);wn=0.;\\n#if HQ\\nwn=1.-smoothstep(.8,4.,L);if(wn>0.)wq=warp(vP.xz*.8)*1.5*wn;\\n#endif\\nvec3 deep=")
one("float shal=smoothstep(.06,.4,body.g);' +","""float shal=smoothstep(.06,.4,body.g);\\n#if HQ\\nif(wn>0.&&shal>0.){float bn=wn*shal*(1.-smoothstep(.2,1.5,L)*.75);float rp=texture2D(tN,vP.xz*27.).a*.55+texture2D(tN,vP.xz*83.).a*.45;body*=mix(1.,.70+.62*rp,bn);float ca=ridge(vP.xz*31.+uT*vec2(.011,.007))*ridge(vP.xz*37.-uT*vec2(.008,-.012));body*=1.+bn*.55*smoothstep(.62,.95,ca)*(1.-uDusk*.6);}\\n#endif\\n' +""")
# --- roofs: ribs and weathering up close
one("uniform float uLit;varying vec3 vP,vN,vC,vE;void main(){vec3 n=normalize(vN);vec3 al=vC*vC;float gl=0.;",
    "uniform float uLit;varying vec3 vP,vN,vC,vE;void main(){vec3 n=normalize(vN);vec3 al=vC*vC;float gl=0.;\\n#if HQ\\nfloat hd=1.-smoothstep(.25,1.1,distance(vP,cameraPosition));if(vE.z<0.&&hd>0.){vec2 rd=normalize(vec2(-n.z,n.x)+1e-5);float rb=dot(vP.xz,rd)*1000./.62;float fw=1.-smoothstep(.25,.7,fwidth(rb));float st=abs(fract(rb)-.5)*2.;al*=mix(1.,.72+.42*smoothstep(.1,.5,st),hd*fw);al*=mix(1.,.74+.5*texture2D(tN,vP.xz*52.).a,hd);}\\n#endif\\n")
# --- more trees on a big screen
one("var cap = small ? 26000 : 70000","var cap = small ? 26000 : 110000")
one("sp = small ? .0125 : .0085","sp = small ? .0125 : .0074")
open(p,'w').write(s)
