// A sample research graph. Small nodes represent papers shared across topics.
function knowledgeMap({c,line,dot,label},p,t) {
  const hub=[217,140];
  const topics=[
    ['Genetics', [78,81], [[33,58],[27,110],[113,37],[119,116],[137,76],[76,137]]],
    ['Oncology', [219,51], [[166,31],[176,77],[204,92],[250,77],[273,38]]],
    ['Diagnostics', [354,101], [[313,49],[398,56],[410,110],[371,145],[306,123],[289,88]]],
    ['Cardiology', [332,216], [[393,242],[406,189],[344,178],[299,171],[276,226],[296,272]]],
    ['Hematology', [116,216], [[63,191],[104,166],[148,173],[176,219],[167,263],[52,250]]]
  ];
  c.save();
  const clock=t*.48+p;
  for(const [i,[,center,nodes]] of topics.entries()) {
    const [x,y]=center;
    const next=topics[(i+1)%topics.length];
    line([center,next[1]],blue,.25,1.3);
    for(const a of nodes) {
      line([a,center],blue,.45,1.15);
      for(const b of [...nodes,...next[2]]) {
        if(a[0]<b[0] && Math.hypot(a[0]-b[0],a[1]-b[1])<62)line([a,b],blue,.2);
      }
    }
    line([center,hub],blue,.62,2);
    const u=(clock+i*.38)%1;
    dot(x+u*(hub[0]-x),y+u*(hub[1]-y),3.2,vermilion);
  }
  c.textAlign='center';
  c.lineJoin='round';
  function caption(text,x,y,size) {
    c.font='600 '+size+'px "Segoe UI", sans-serif';
    c.globalAlpha=1;
    c.strokeStyle=paper;
    c.lineWidth=6;
    c.strokeText(text,x,y);
    label(text,x,y,ink,1);
  }
  topics.forEach(([text,[x,y],nodes],i)=>{
    nodes.forEach(([a,b],j)=>{
      const r=2.5+(i+j)%3;
      dot(a,b,r+1.4,paper);
      dot(a,b,r,j===i ? vermilion : blue,.88);
    });
    dot(x,y,17,blue,.11);
    dot(x,y,10,blue);
    dot(x,y,7,paper);
    dot(x,y,4.5,blue);
    caption(text,x,y+(i<3?-20:32),15);
  });
  dot(...hub,24+2*Math.sin(clock*4),vermilion,.14);
  dot(...hub,14,paper);
  dot(...hub,11,vermilion);
  caption('Biomarkers',hub[0],hub[1]+35,17);
  c.restore();
}

// Schematic mainland and Corsica. City markers are examples, not vacancies.
function franceMap({c,line,dot,label},p,t) {
  const land=new Path2D(`
    M201 20 L219 14 223 22 230 21 234 28 242 28 245 35 253 38
    258 34 258 41 268 46 278 46 282 52 292 53 302 59 310 57 326 62
    320 73 315 86 315 98 310 103 305 101 300 106 301 110 291 121
    284 127 284 135 291 130 298 130 301 139 297 144 303 151 299 159
    292 161 297 167 293 171 301 178 297 185 306 191 314 192 311 201
    303 207 296 216 284 222 273 221 268 217 261 219 252 215
    Q229 219 231 235 L233 242 224 241 216 246 205 241 193 241
    183 235 173 237 165 234 157 235 147 231 148 227 140 226 137 220
    Q149 216 151 188 L155 186 151 185 154 164 161 171 157 161
    151 159 149 151 143 149 140 141 132 137 128 126 133 123
    121 124 120 118 115 119 117 115 110 115 108 111 99 111 94 105
    84 105 81 101 91 99 83 96 92 94 87 90 79 92 80 86 94 82
    97 85 104 81 108 77 115 79 122 86 125 82 133 83 134 87 144 85
    140 78 141 75 136 62 146 63 148 69 162 71 174 65 168 63
    171 57 187 52 193 46 196 42 201 37 Z
    M348 225 L350 229 349 239 352 251 347 260 346 272 338 268
    335 263 337 260 331 256 335 253 330 248 334 242 340 238 346 238 Z`);
  c.save();
  c.lineJoin='round';
  c.globalAlpha=1;
  c.save();
  c.translate(0,4);
  c.fillStyle='#becdf6';
  c.fill(land);
  c.restore();
  const wash=c.createLinearGradient(130,20,280,254);
  wash.addColorStop(0,'#edf5ff');
  wash.addColorStop(1,'#d4e0ff');
  c.fillStyle=wash;
  c.fill(land);
  c.save();
  c.clip(land);
  for(let x=85;x<354;x+=19)line([[x,10],[x,275]],blue,.11,.8);
  for(let y=17;y<275;y+=26.6)line([[80,y],[354,y]],blue,.11,.8);
  c.restore();
  c.strokeStyle=blue;
  c.lineWidth=1.6;
  c.stroke(land);
  c.font='600 15px "Segoe UI", sans-serif';
  c.textBaseline='middle';
  for(const [name,x,y,u,v,side] of [
    ['Paris',215,74,164,32,-1],
    ['Rennes',139,93,76,113,-1],
    ['Bordeaux',159,167,96,178,-1],
    ['Toulouse',198,213,130,248,-1],
    ['Lyon',262,156,353,152,1],
    ['Marseille',272,221,245,268,1]
  ]) {
    line([[x,y],[u-side*18,v],[u,v]],ink,.57,1.1);
    dot(x,y,6,paper);
    dot(x,y,4,blue);
    c.textAlign=side===1?'left':'right';
    label(name,u+side*6,v,ink,1);
  }
  // Keep the focus on Strasbourg as the visual anchor of the visit.
  const pulse=(t*.42+p)%1;
  dot(318,81,9+22*pulse,vermilion,.26*(1-pulse));
  dot(318,81,4,paper);
  dot(318,81,2.4,vermilion);
  c.fillStyle=vermilion;
  c.fill(new Path2D('M318 80 Q304 65 304 58 A14 14 0 1 1 332 58 Q332 65 318 80 Z'));
  line([[312,58],[324,58]],paper,1,3.8);
  line([[318,52],[318,64]],paper,1,3.8);
  c.textAlign='left';
  c.font='700 16px "Segoe UI", sans-serif';
  label('Strasbourg',339,59,ink,1);
  c.restore();
}
