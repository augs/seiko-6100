module Shaders exposing (programs)

import Json.Encode as E


programs =
    E.object
        [ ( "vertex", E.string """
 varying vec3 n,p,eye;
 varying float frontFace;
 uniform float finish;
 uniform vec2 turnCenter;
 varying vec2 artwork;
 void main(){
   p=position;
 artwork=uv;
   vec3 localNormal=normal;
   frontFace=localNormal.z;
   n=normalMatrix*localNormal;
   vec4 v=modelViewMatrix*vec4(p,1.);eye=v.xyz;gl_Position=projectionMatrix*v;
 p.xy-=turnCenter;
 }""" )
        , ( "fragment", E.string """varying vec3 n,p,eye;
 varying float frontFace;
 varying vec2 artwork;
 uniform sampler2D engraving;
 uniform bool engraved;
 uniform float crownPlane,rimRadius,discFade;
 uniform vec2 turnCenter;
 uniform vec2 spot; uniform vec3 base,pigment; uniform bool diagram; uniform float finish,highlight;
 float hash(vec2 p){vec3 a=fract(vec3(p.xyx)*.1031);a+=dot(a,a.yzx+33.33);return fract((a.x+a.y)*a.z);}
 float warp(vec2 p){
   vec2 i=floor(p), f=fract(p);
   f=f*f*(3.-2.*f);
   return mix(mix(hash(i),hash(i+vec2(1.,0.)),f.x),mix(hash(i+vec2(0.,1.)),hash(i+vec2(1.,1.)),f.x),f.y)-.5;
 }
 // Cross-feed is radial or axial. Cartesian samples have no angular seam.
 float turnedGrain(float feed,vec2 xy){
   return .7071*(warp(vec2(feed,xy.x))+warp(vec2(feed+31.7,xy.y)));
 }
 float panels(vec2 r){
   float across=dot(r,vec2(.55,.83)),along=dot(r,vec2(.83,-.55));
   float key=smoothstep(-.12,.16,across)*(1.-smoothstep(.16,.48,across));
   float strip=smoothstep(-.52,-.3,across)*(1.-smoothstep(-.3,-.08,across));
   return clamp((key+.65*strip)*(1.-.35*smoothstep(.1,.6,abs(along)))+.16*across,0.,1.);
 }
 float strands(vec2 p){
   float u=p.x+.016*warp(p*vec2(2.1,.32))+.047*warp(p*vec2(.7,.12));
   float fiber=warp(vec2(u*12.4,p.y*.46));
   float fine=warp(vec2(u*22.7,p.y*.74));
   float broken=.83+.48*warp(vec2(u*4.,p.y*.61));
   return .046*warp(vec2(u*4.2,p.y*.23))+.118*fiber*broken+.089*fine+.033*warp(vec2(u*35.,p.y*2.9));
 }
 void main(){
 vec3 N=normalize(n)*(gl_FrontFacing?1.:-1.);
 vec3 R=reflect(normalize(vec3(eye.xy*.046,-1.)),N);
 float a=atan(p.y,p.x)+.5*R.x-.8*R.y;
 float t=R.x*.77+R.y*.55;
 float l=.56+.36*cos(t*6.2+1.2)+.21*sin(R.y*8.-.3)+.19*sin(t*14.);
 l+=.56*smoothstep(.63,.92,cos(t*11.-2.7))+.28*smoothstep(.8,.97,cos(R.y*16.+1.));
 float face=smoothstep(.84,1.,abs(N.z));
 float line=finish==1.?length(p.xy):p.y+.19*p.x;
 float rays=.68+.22*cos(2.*a+1.)+.21*sin(4.*a-1.)+.13*sin(6.*a);
 // Grain is smooth noise faded out before it reaches pixel pitch; hard
 // hashed bands alias into streaks.
 float grain=warp(vec2(line*95.,length(p.xy)*.8))*(1.-smoothstep(.2,.7,fwidth(line*95.)));
 float noise=warp(p.xy*118.)*(1.-smoothstep(.2,.7,fwidth(p.x*118.)));
 if(finish==1.)l=mix(l,rays+.24*l,face*.88);
 if(finish>=3.)l=.79+.23*cos(2.*a+.5)+.26*l;
 if(finish==0.)l=mix(l,.87+.15*cos(t*8.)+.15*sin(R.y*8.-R.x*4.)+.19*l,face*.83);
 l=clamp(l,.17,1.85)+.09*grain+.065*noise;
 vec3 c=base*l+vec3(.055,.062,.072)*(1.-face)+vec3(max(0.,l-1.02)*.54);
 // Millimetre-space machining. Filter the finer passes as they approach a pixel.
 if((finish>=13. && finish<=16.)||finish==35.){
   bool plate=finish==13.||finish==35.;
   bool weight=finish==16.;
   bool turned=finish==14.||weight;
   float radius=length(p.xy);
   float az=atan(p.y,p.x);
   vec2 axis=plate ? vec2(.445,.896) : vec2(.48,-.877);
   float crossFeed=turned ? radius : dot(p.xy,axis);
   float along=dot(p.xy,vec2(-axis.y,axis.x));
   float resolution=fwidth(crossFeed);
   vec2 track=vec2(crossFeed,along);
   float sweep=turned ? turnedGrain(radius*7.,p.xy*.46) : warp(track*vec2(7.,.46));
   float hair=turned ? turnedGrain(radius*42.,p.xy*1.15) : warp(track*vec2(42.,1.15));
   float silk=turned ? turnedGrain(radius*125.,p.xy*3.4) : warp(track*vec2(125.,3.4));
   // Broad sweeps read as streaks at watch scale; keep the grain fine.
   float grainLine=.022*sweep+.1*hair*(1.-smoothstep(.015,.094,resolution))+.09*silk*(1.-smoothstep(.006,.034,resolution));
   float grooves=sin(crossFeed*252.+.55*sweep)*(1.-smoothstep(.006,.022,resolution));
   vec2 light=R.xy-.26*spot;
   // A flat face takes one broad reflection; tying it to position drew
   // parallel streaks across the plate.
   float band=dot(light,axis);
   float strip=exp(-155.*pow(abs(band-.16),2.))+.55*exp(-70.*pow(abs(band+.36),2.));
   float fan=cos(2.*az+2.3*light.x-2.8*light.y+.7);
   float glint=pow(max(0.,fan),7.);
   float polish=turned ? .76+.24*fan+.12*cos(4.*az+.7+light.y*4.)+.26*glint
                         : .77+.235*cos(7.*band-1.4)+.14*sin(8.8*light.y+1.)+.29*strip;
   float side=.52+.39*cos(7.*R.x+1.5*R.y)+.36*smoothstep(.72,.99,cos(13.*R.y-2.*R.x));
   float flatFace=smoothstep(.72,.995,abs(frontFace));
   float sheen=mix(side,polish,flatFace)+grainLine+.024*grooves+.04*noise;
   vec3 tint=plate ? vec3(1.02,1.02,1.04) : weight ? vec3(1.04,1.045,1.06) : vec3(1.);
   c=base*tint*sheen+vec3(.08,.09,.12)*(1.-flatFace)+.51*max(0.,sheen-1.04);
   if(plate){
     c=mix(c,base*(.88+.082*cos(7.*band-1.4)+.10*strip+.068*sin(light.y*8.)+.6*grainLine+.04*noise),flatFace);
     c*=.8+.2*smoothstep(.35,1.15,p.z);
     if(abs(p.z-3.909)<.001)c*=.56;
     c*=1.-.1*smoothstep(.50,.57,p.z)*(1.-smoothstep(.65,.72,p.z));
     if(finish==35.){
       // Circular cutter marks on the recessed train deck, linear brushing on the lands.
       float faceCut=smoothstep(.54,.57,p.z)*(1.-smoothstep(.80,.822,p.z));
       float spotFace=1.-smoothstep(.002,.008,min(abs(p.z-.588),abs(p.z-.71)));
       float pixel=fwidth(radius);
       float feed=radius+.012*warp(p.xy*2.2);
       float cuts=.073*turnedGrain(feed*17.,p.xy*3.4)*(1.-smoothstep(.027,.092,pixel))
                 +.15*turnedGrain(feed*49.,p.xy*4.8)*(1.-smoothstep(.009,.04,pixel));
       float tooling=.051*warp(p.xy*12.)+.054*noise;
       float floorMask=faceCut*(1.-spotFace)*smoothstep(.92,.998,frontFace);
       vec3 deck=base*vec3(.97,1.,1.02)*(.50+.135*smoothstep(.62,.80,p.z)+.046*fan+cuts+tooling);
       c=mix(c,deck,floorMask);
       float bevel=smoothstep(.24,.56,frontFace)*(1.-smoothstep(.89,.99,frontFace));
       c=mix(c,vec3(.98,.95,.86)*(.9+.12*cos(t*7.)+tooling),bevel*.69);
     }
   }
   if(finish==14. || weight){
      float satin=.86+.11*fan+.05*glint+.11*cos(4.*az+.7+light.y*4.)+grainLine+.041*noise;
      c=mix(c,base*satin,flatFace*(weight?.95:.72));
      if(weight && frontFace<0.){
        float bevel=smoothstep(.12,.55,-frontFace)*(1.-smoothstep(.86,.998,-frontFace));
        c=mix(c,vec3(.96,.92,.76)*(.97+.18*fan+.1*grainLine),bevel);
      }
   }
 }
 // Broad reflections on the winding wheels move with the light, not with the teeth.
 if(finish==24. || finish==25. || finish==26. || finish==31.){
   float radius=length(p.xy);
   float plane=smoothstep(.77,.98,abs(frontFace));
   vec2 light=R.xy-.21*spot;
   float band=dot(light,vec2(.69,-.72));
   float grain=.062*turnedGrain(31.*radius,p.xy*1.31)+.055*noise;
   float reflection=.88+.082*cos(6.*band+.4)+.047*cos(2.*a);
   float edge=.37+.56*smoothstep(-.71,.82,R.y-.31*R.x);
   if(finish==24.){
     reflection=.22+.06*sin(4.*band)+.53*smoothstep(.175,.245,band)+.16*smoothstep(.83,.99,cos(7.*band));
     reflection+=.19*smoothstep(2.72,2.86,radius);
   }else if(finish==31.){
     float depth=crownPlane-p.z;
     float recess=smoothstep(.015,.085,depth);
     float bevel=1.-smoothstep(.05,.21,abs(abs(frontFace)-.707));
     reflection=.93-.145*recess+.065*cos(2.*a-1.)+.06*cos(5.*band);
     reflection-=.33*smoothstep(.108,.16,depth);
     edge=mix(edge,.97+.36*cos(a+.3),bevel);
   }else if(finish==25.){
     reflection-=.63*smoothstep(-.16,-.07,band);
     reflection+=.16*smoothstep(.84,.99,cos(6.*band-1.1));
   }else{
     float hub=1.-smoothstep(3.98,4.55,radius);
     grain+=.68*strands(vec2(dot(p.xy,vec2(.54,.84)),dot(p.xy,vec2(-.84,.54))));
     reflection=.94+.06*sin(5.3*band)-.19*hub;
   }
   c=base*(mix(edge,reflection,plane)+grain)+vec3(.09,.085,.07)*(1.-plane);
 }
 if(finish==29.){
    float edge=1.-smoothstep(.85,.998,abs(frontFace));
    float raceLight=.64+.31*cos(a+.47)+.13*R.y;
    c=mix(base*.86,vec3(.91,.86,.69)*raceLight,edge)+noise*.035;
 }
 if(finish==34.){
    float surface=smoothstep(.8,.99,abs(frontFace));
    float cut=smoothstep(.016,.078,crownPlane-p.z)*smoothstep(0.,.6,frontFace);
    float brushed=.86+.14*cos(4.*R.y-2.*R.x)+.08*strands(p.xy*1.2)+.055*noise;
    float wall=.44+.54*pow(abs(R.x),3.);
    float polish=.1*smoothstep(.7,1.,cos(6.*R.x+3.*R.y));
    c=base*mix(wall,brushed+polish,surface)*(1.-.39*cut);
 }
 if(finish==33.){
    float face=smoothstep(.94,.999,abs(frontFace));
    float grain=.066*strands(p.xy*1.35)+.05*noise;
    float reflection=.94+.09*cos(5.*R.x-2.*R.y)+grain;
    float folded=mix(.58,1.,smoothstep(.14,.43,p.z));
    c=base*mix(.38+.24*cos(7.*R.y),reflection,face)*folded;
    if(p.z>.5)c*=.8+.48*pow(abs(cos(3.*a)),6.);
 }
 if(finish==32.){
    float radius=length(p.xy);
    float shaft=1.-smoothstep(.87,.93,radius);
    float plane=smoothstep(.92,.999,abs(frontFace));
    float lathe=.76+.11*cos(2.*a+.5)+.12*turnedGrain(48.*radius,p.xy);
    float edge=.46+.42*pow(abs(sin(3.*a-.3)),6.);
    c=base*mix(edge,lathe,plane)+.025*noise;
    c=mix(c,vec3(.82,.83,.85)*(.86+.29*cos(8.*R.y-3.*R.x))+.05*noise,shaft);
 }
 if(finish==19.){
    float gleam=.5+.5*cos(2.*a-1.3);
    c=base*(.93+.33*gleam)+.16*gleam+.06*noise;
 }
 if(finish==20. || finish==21. || finish==23.){
   float radius=length(p.xy);
   float az=atan(p.y,p.x);
   float fan=cos(2.*a-2.9);
   float lathe=smoothstep(.96,.999,abs(frontFace));
   float side=1.-smoothstep(.04,.22,abs(frontFace));
   float feed=mix(radius,p.z,side);
   float grain=.16*turnedGrain(feed*22.,p.xy*.54)+.11*turnedGrain(feed*41.,p.xy*.85);
   grain+=.085*turnedGrain(feed*78.,p.xy*1.4)*(1.-smoothstep(.009,.05,fwidth(feed)));
   float spec=pow(max(0.,cos(3.*a+.95)),12.);
   vec3 brushed=base*(.94+.10*fan+.135*spec+.79*grain)+.14*spec+.026*noise;
   vec3 edge=base*(.93+.4*fan)+vec3(.53,.51,.37)*(.53+.47*cos(4.*a));
   c=mix(edge,brushed,lathe);
   c=mix(c,brushed*(.76+.19*cos(4.*a))+.18*spec,side);
   if(finish==21. && radius<.86*rimRadius)
     c=base*(.88+.18*fan+strands(p.xy*1.7))+.1*spec;
 }
 if(finish==22.){
   float glint=pow(max(0.,cos(8.*R.y-2.*R.x+.74)),9.);
   c=base*(.74+.35*glint)+.024*noise+.028*grain;
 }
 if(finish==17. || finish==18. || finish==27. || finish==28.){
   float band=dot(R.xy,vec2(.91,.42))+.05*spot.x;
   float gloss=.42+.26*cos(8.*R.y-3.*R.x)+.23*sin(11.*band);
   float lineLight=smoothstep(.61,.97,cos(14.*band-1.4));
   float reflection=smoothstep(.75,.97,cos(11.*R.y-5.*R.x+.45));
   c=base*(gloss+.44*lineLight+.29*reflection)+vec3(.09,.11,.15)*(1.-abs(N.z));
   c+=vec3(.19,.20,.22)*pow(max(0.,cos(21.*band+.95)),18.);
   if(finish!=18.){
     float recess=abs(crownPlane)-sign(crownPlane)*p.z;
     float land=smoothstep(.87,.999,abs(frontFace));
     c=.57*c+base*(.43+.042*noise);
     // A driver slot has a machined steel floor and catches light on the lip.
     float floorLight=.55+.075*cos(5.*band+.52)+.05*noise;
     float lip=1.-smoothstep(.025,.095,abs(abs(frontFace)-.707));
     c=mix(c,base*floorLight+.1*c,smoothstep(.018,.065,recess)*land);
     c+=lip*(.11+.1*R.y);
     float radius=length(p.xy);
     if(finish==27.){
       float grained=.94+.09*cos(6.*band-.8)+.095*noise+.044*turnedGrain(35.*radius,p.xy);
       c=mix(c,base*grained,land*(1.-smoothstep(.005,.045,recess)));
     }
     if(finish==28.){
       float flange=smoothstep(1.29,1.40,radius);
       float satin=.94+.06*cos(2.*a)+.055*turnedGrain(31.*radius,p.xy);
       c=mix(c,base*(satin+.03*noise),flange*land);
     }
   }
   c+=vec3(.12,.13,.14)*pow(max(0.,dot(R,normalize(vec3(-.24,.44,.86)))),24.);
 }
 // Polished metal mirrors two soft light panels. No two parts sit perfectly
 // level, so each catches them at its own angle.
 bool steel=(finish>=13. && finish<=17.)||(finish>=24. && finish<=28.)||finish==31.||finish==34.||finish==35.;
 bool gilt=finish==20.||finish==21.||finish==23.;
 if(steel||gilt){
   vec2 tilt=vec2(hash(turnCenter+finish),hash(turnCenter.yx+7.3+finish))-.5;
   float mirror=panels(R.xy-.26*spot+.16*tilt+.03*grain);
   float amount=gilt ? .6 : 1.;
   c*=1.+amount*(.36*mirror-.09);
   c+=amount*mirror*mirror*.035*smoothstep(.2,.7,c.g);
   // Roll highlights off so machining and engraving survive in the glare.
   vec3 over=max(vec3(0.),c-.76);
   c=min(c,vec3(.76))+.235*(1.-exp(-over/.3));
 }
 if(engraved){
   vec2 delta=vec2(.00045,-.00057);
   float mark=texture2D(engraving,artwork).r;
   float edge=texture2D(engraving,artwork+delta).r-texture2D(engraving,artwork-delta).r;
   c=c*(.86+.14*mark)+.47*edge;

 }
 if(finish==6.){
   if(frontFace<=.25){
     // Plain unpatterned satin brass/nickel-silver back of the dial blank (zero linen pattern on back!)
     c=vec3(.75,.72,.66)*clamp(.68+.28*l,0.4,1.25)+.018*noise;
   }else{
     float r=length(p.xy)/9.79;
     vec3 dial=mix(vec3(.823,.786,.702),vec3(.602,.609,.652),smoothstep(.03,.61,r));
     dial=mix(dial,vec3(.15,.211,.361),smoothstep(.47,.94,r));
     dial=mix(dial,vec3(.038,.071,.16),smoothstep(.82,1.,r));
     vec2 cloth=mat2(.99989,.0148,-.0148,.99989)*p.xy;
     vec2 light=R.xy-spot*.48;
     float along=exp(-17.*pow(abs(light.x+.13*light.y+.07),2.));
     float across=exp(-19.*pow(abs(light.y-.08*light.x-.14),2.));
     // High-detail multi-scale vintage Seiko 809LR woven linen silk threads + micro-slub + over/under weave
     float warpThread=sin(cloth.x*58.+warp(cloth*vec2(3.5,1.4))*1.8)*(.68+.45*warp(vec2(cloth.x*6.,cloth.y*.55)));
     float weftThread=sin(cloth.y*58.+warp(cloth.yx*vec2(3.5,1.4))*1.8)*(.68+.45*warp(vec2(cloth.y*6.,cloth.x*.55)));
     float microCross=sin(cloth.x*116.)*sin(cloth.y*116.)*.038;
     float fineLinen=.058*(.85+.65*along)*warpThread+.056*(.85+.62*across)*weftThread+microCross;
     float filaments=warp(cloth*vec2(46.,1.1))+warp(cloth.yx*vec2(44.,1.35));
     float weave=(.86+.62*along)*strands(cloth)+(.84+.58*across)*strands(cloth.yx+32.)+fineLinen+.052*filaments+.022*noise;
     float sheen=.088*cos(3.1*R.x+R.y)+.067*sin(4.*R.y-R.x)+.12*exp(-10.*pow(abs(R.x-.2*R.y+.24),2.));
     c=dial*(.848+sheen+.071*along+.048*across)+weave*(.56+.48*dial.r)+vec3(.056,.066,.127)*max(0.,cos(7.*R.x+4.*R.y))*(1.-dial.r);
     c*=.46+.54*face;
   }
 }
     if(finish==7.){
   float band=R.x*.84+R.y*.44;
   float studio=.31+.36*smoothstep(-.86,.63,cos(7.*R.y-3.*R.x))+.52*smoothstep(.32,.49,cos(12.*band-1.1))+.33*smoothstep(.87,.94,cos(16.*R.y));
   c=base*studio+.017*noise+.32*max(0.,studio-1.)+vec3(.12,.125,.14)*(1.-face);
 }
 if(finish==10.){
   float softbox=R.x-.42*R.y-.13*spot.x+.05*spot.y;
   float spec=pow(max(0.,cos(softbox*14.+1.67)),12.);
   float rim=.12+.77*smoothstep(-.87,.6,-N.x+N.y);
   c=base*mix(rim,.21+.12*R.y+.52*spec,face)+.013*noise;
 }
 if(finish==9.)c=base*(.91+.045*cos(t*5.)+.051*noise)+.025*noise;
 if(finish==36. || finish==38.){
   // FR-4 / polyimide watch PCB solder mask with woven glass-cloth micro-texture and satin lacquer sheen.
   vec2 weave=p.xy*26.;
   float fib=sin(weave.x)*sin(weave.y)*.035+.025*warp(p.xy*14.);
   float sheen=pow(max(0.,dot(R,normalize(vec3(.28,.52,.81)))),18.)*.24;
   float sideShade=.62+.38*face;
   float traceLift=finish==38. ? (.16+.12*cos(4.*R.x+3.*R.y)) : 0.;
   c=base*(.86+.12*cos(t*4.)+fib+traceLift)*sideShade+vec3(.22,.34,.28)*sheen;
 }
 if(finish==37.){
   // Amorphous-silicon Eco-Drive photovoltaic wafer with 6 radial collector lines and glass reflection.
   float sector=abs(sin(atan(p.y,p.x)*3.));
   float collector=1.-smoothstep(.018,.045,sector)*smoothstep(2.4,3.2,length(p.xy));
   float glass=pow(max(0.,dot(R,normalize(vec3(.25,.55,.8)))),28.)*.45;
   float tiltBand=.84+.16*cos(3.*R.x+2.*R.y);
   c=mix(base*tiltBand,vec3(.55,.64,.76),collector*.38)+vec3(.55,.68,.92)*glass;
 }
 if(finish==11. || finish==30.){
   vec3 viewDir=normalize(vec3(-eye.xy*.012,1.));
   float fresnel=pow(1.-abs(dot(N,viewDir)),2.2);
   vec3 soft=normalize(vec3(.015,.61,1.));
   float window=pow(max(0.,dot(R,soft)),22.);
   float strip=pow(max(0.,dot(R,normalize(vec3(-.14,-.84,.56)))),35.);
   float cavity=clamp(.36+.54*N.z+.28*R.y,0.,1.);
   c=mix(base*vec3(.49,.53,.65),base,cavity);
   if(finish==30.){
     vec2 optical=p.xy-.032*N.xy;
     float lens=length(optical);
     float pupil=smoothstep(.11,.21,lens);
     c=base*(.51+.42*pupil)+vec3(.096,.125,.117)*smoothstep(.14,.42,lens);
     c+=.17*pow(max(0.,dot(R,soft)),8.);
   }
   c=mix(c,vec3(1.,.89,.94),clamp(.035+fresnel*.6+window*.72+strip,0.,1.));
 }
 if(finish==5.){
   // Polished corundum: no directional grinding or metal grain.
   float glint=pow(max(0.,dot(R,normalize(vec3(-.35,.6,.72)))),16.);
   float gleam=pow(max(0.,cos(t*9.-.85+p.x*.88+p.y*.61)),16.);
   float internal=.5+.5*sin(2.*a+R.x-R.y);
   vec3 deep=base*vec3(.61,.49,.68);
   c=mix(deep,base,.30+.48*face+.20*internal);
   c=mix(c,vec3(1.,.84,.94),.18*gleam+.45*glint+.08*internal);
   c+=vec3(.24,.19,.22)*(1.-face)*smoothstep(.65,.96,R.y);
 }
 if(diagram){
   vec3 enamel=(finish==5.||finish==11.||finish==30.)?vec3(1.,.63,.715):pigment;
   c=enamel*(.79+.17*abs(N.z)+.105*dot(N,normalize(vec3(-.54,.81,.24))));
 }
 float alpha=1.-discFade;
 if(finish==12.){
   float grazing=pow(1.-abs(dot(N,normalize(eye))),2.);
   float strip=pow(max(0.,cos(8.*R.x+3.*R.y)),14.);
   c=mix(base,vec3(1.),.16+.6*strip);
   alpha=.235+.43*grazing+.14*strip;
 }
 // Selection flashes as a neutral rim glow, not a colored fill.
 float rim=pow(1.-abs(N.z),2.);
 c+=vec3(.9,.94,1.)*highlight*(.42+1.2*rim);
 // Dither below one 8-bit step, or the slow gradients band.
 c+=(hash(gl_FragCoord.xy)-.5)/255.;
 gl_FragColor=vec4(c,alpha);}""" )
        , ( "postVertex", E.string """varying vec2 v;void main(){v=uv;gl_Position=vec4(position.xy,0.,1.);}""" )
        , ( "postFragment", E.string """varying vec2 v;uniform sampler2D img,depth;uniform vec2 scale,resolution;uniform bool diagram;
 void main(){vec4 c=texture2D(img,v);float z=texture2D(depth,v).x;if(z<1.){
 vec2 px=1./max(vec2(1.),resolution);
 if(diagram){
    vec2 stepUV=1.2*px;
    float edge=0.;
    for(int i=0;i<4;i++){
       vec2 delta=stepUV*vec2(cos(float(i)*.785398),sin(float(i)*.785398));
       float high=texture2D(depth,v+delta).r;
       float low=texture2D(depth,v-delta).r;
       edge=max(edge,abs((high+low-2.*z)*100.));
    }
    c.rgb*=1.-.47*smoothstep(.018,.112,edge);
    gl_FragColor=c;return;
 }
 float oc=0.;float a=fract(dot(gl_FragCoord.xy,vec2(.754877,.56984)))*6.28;
 vec2 dir=vec2(cos(a),sin(a));
 for(int i=0;i<22;i++){
 float t=(float(i)+.5)/22.;float r=.042+t*t*.94;
 float d=(z-texture2D(depth,v+dir*r*scale).x)*100.;
 oc+=smoothstep(.015,r*.65+.04,d)*(1.-smoothstep(1.3,4.,d))*(1.-.42*t);
 dir=mat2(-.737,.675,-.675,-.737)*dir;}
 float shadow=0.;
 for(int i=0;i<12;i++){
    float d=.036+.028*float(i);
    float delta=(z-texture2D(depth,v+scale*d*(vec2(-.48,.9)+dir*.18)).x)*100.;
    shadow+=smoothstep(.95*d,1.63*d,delta);
    dir=mat2(-.737,.675,-.675,-.737)*dir;
 }
 float forward=(texture2D(depth,v+px*vec2(-1.,1.)).r-z)*100.;
 float back=(texture2D(depth,v+px*vec2(1.,-1.)).r-z)*100.;
 float bevel=smoothstep(.012,.1,max(forward,back))*smoothstep(.012,.1,forward+back);
 c.rgb*=exp(-oc*.079-.041*shadow);
 c.rgb+=bevel*(forward>back ? .18 : -.08);
 }
 gl_FragColor=c;}""" )
        ]
