// One 2,500-unit bay. Keep the instruments separate from the window and
// worktop so the camera can pass them in front of the glazing.
function makeLabTextures() {
  let c, seed=31179;
  const random=()=> (seed=seed*16807%2147483647)/2147483647;
  const pick=a=>a[Math.floor(random()*a.length)];
  const dark='#243544', steel='#77939b', cobalt='#2858bf', red='#ef623e';
  const white=['#a2b7bc','#eff7f7','#fff','#dde9eb','#91a8af'];
  const metal=['#49606b','#b6c7d0','#f5fbff','#8fa1a8','#3d515c'];
  const black=['#14212c','#435865','#2d424f','#101a28'];

  function surface(w,h) {
    const canvas=document.createElement('canvas');
    canvas.width=w;
    canvas.height=h;
    c=canvas.getContext('2d');
    c.lineJoin=c.lineCap='round';
    return canvas;
  }
  function gradient(x,y,dx,dy,colors) {
    const g=c.createLinearGradient(x,y,x+dx,y+dy);
    colors.forEach((v,i)=>g.addColorStop(i/(colors.length-1),v));
    return g;
  }
  function rect(x,y,w,h,paint,r=0) {
    c.fillStyle=Array.isArray(paint)?gradient(x,0,w,0,paint):paint;
    if(!r || !c.roundRect) c.fillRect(x,y,w,h);
    else {
      c.beginPath();
      c.roundRect(x,y,w,h,r);
      c.fill();
    }
  }
  function band(y,h,...colors) {
    rect(0,y,c.canvas.width,h,gradient(0,y,0,h,colors));
  }
  function path(points,paint,weight) {
    c.beginPath();
    for (const [x,y] of points)c.lineTo(x,y);
    if(weight) {
      c.strokeStyle=paint;
      c.lineWidth=weight;
      c.stroke();
    } else {
      c.fillStyle=paint;
      c.fill();
    }
  }
  function oval(x,y,rx,ry,paint) {
    c.fillStyle=paint;
    c.beginPath();
    c.ellipse(x,y,rx,ry,0,0,Math.PI*2);
    c.fill();
  }
  function local(x,y,angle,draw) {
    c.save();
    c.translate(x,y);
    c.rotate(angle);
    draw();
    c.restore();
  }
  function base(x,r) {
    oval(x,522,r,8,'#2d434932');
    oval(x,520,r*.84,6,'#25374442');
  }

  // Paint an extra pane alongside the repeating wall. Its view of Strasbourg
  // is used only once, behind the test tubes in the first laboratory scene.
  const glazing=surface(3000,1415);
  band(0,1415,'#91caec','#ddf1fb','#fff4d9','#dce7dc');
  for(let i=0;i<32;i++) {
    const x=random()*glazing.width,y=120+random()*352;
    for(let j=0;j<7;j++)oval(x+random()*245,y+random()*18,55+random()*90,7+random()*20,'#ffffff1d');
  }
  // Soft, distant roofs and treetops keep the equipment legible in silhouette.
  for(let x=-25;x<glazing.width;x+=10) {
    const y=600+23*Math.sin(x/131)+9*Math.cos(x/44)+random()*8;
    rect(x,y,11,200,'#b3c9ce');
  }
  drawCathedral(c,2634,320,.265,.238);
  for(let x=-54;x<glazing.width;) {
    const w=125+random()*130, y=x+w>2580 ? 724+random()*43 : 620+random()*105;
    const roof=pick(['#c78c77','#8398a4','#b48370']);
    rect(x,y,w,195,pick(['#f5d6b7','#fff4dc','#e7c7a6']));
    rect(x+w*.73,y-94,17,76,roof);
    path([[x-4,y],[x+38,y-69],[x+w-34,y-69],[x+w+5,y]],roof);
    for(let i=x+21;i<x+w-20;i+=39) {
      rect(i,y+20,17,38,'#76878b');
      rect(i,y+86,17,38,'#76878b');
    }
    x+=w;
  }
  for(let i=0;i<44;i++) {
    const x=random()*glazing.width,y=(x>2450 ? 781 : 699)+random()*125;
    oval(x,y,108,94,'#799b7b');
    for(let j=0;j<55;j++) {
      const a=random()*Math.PI*2, r=Math.sqrt(random())*114;
      oval(x+Math.cos(a)*r,y+Math.sin(a)*r,24,17,
        Math.sin(a)<-.58?pick(['#a5bd77','#d6da8a','#b9ce82']):pick(['#689679','#83a66d']));
    }
  }
  band(0,830,'#f9ffff10','#f8ffff2a','#ebf9fc71');
  for(let x=0;x<glazing.width;x+=500) {
    path([[x,90],[x+330,90],[x+34,800],[x,800]],'#ffffff24');
    path([[x+364,90],[x+394,90],[x+98,800],[x+68,800]],'#ffffff21');
    rect(x,0,500,820,['#51657637','#ffffff04','#f9ffff24']);
  }
  band(0,92,'#a4b1b1','#f8f8ef','#d4dfe0');
  band(92,35,'#253b4861','#435a6300');
  band(274,22,'#95a7ae','#e5ecea','#f7f8ef');
  band(296,14,'#5d798844','#5d798800');
  for(let x=0;x<=glazing.width;x+=500) {
    rect(x-17,0,34,810,['#7f9296','#b6c5c6','#f5faf7','#fffef7','#b2bfc1']);
    rect(x-1,0,2,810,'#8e9da5');
  }
  band(801,614,'#f5f8f2','#bacaca','#d9e3e1');
  band(798,24,'#fcfff8','#f2f4ee','#c1cccb');
  band(822,18,'#78969e','#cfdedc');
  band(844,54,'#bdcecd','#e2ece9','#c5d6d6');
  for(let x=250;x<glazing.width;x+=500) {
    rect(x-65,847,130,48,'#ecf2ee',6);
    for(let i=-1;i<=1;i++) {
      oval(x+42*i,871,16,16,'#a1b0ae');
      oval(x+42*i,873,14,14,'#d7e3de');
      for(const d of [-1,1])oval(x+42*i+d*6,873,2.5,2.5,dark);
    }
  }

  const lab=surface(2500,1415);
  c.drawImage(glazing,0,0);
  const labWindow=surface(500,1415);
  c.drawImage(glazing,-2500,0);

  const instruments=surface(2500,530);
  const glass=['#5f869cba','#ffffffde','#e6fbff72','#b2e2f364','#83aabeab'];
  function flask(x,h,r,liquid) {
    const y=520-h;
    base(x,r+12);
    local(x,y,0,()=>{
      const rim=r*.26;
      const outline=[[-rim,0],[-rim,h*.36],[-r,h-13],[-r+8,h],[r-8,h],[r,h-13],[rim,h*.36],[rim,0]];
      path(outline,gradient(-r,0,r*2,0,glass));
      path(outline,'#638294ba',3);
      rect(-rim-4,-3,2*rim+8,10,glass,4);
      path([[-r*.62,h*.72],[-r+6,h-13],[-r+12,h-5],[r-12,h-5],[r-6,h-13],[r*.62,h*.72]],liquid);
      oval(0,h*.72,r*.62,5,'#ffffff64');
      path([[-rim*.5,12],[-rim*.5,h*.38],[-r*.8,h-15]],'#ffffffc7',6);
      for(let j=0;j<7;j++)rect(-5,h-25-j*12,j%2?10:21,2.5,'white');
    });
  }
  function tubes(x,y,count) {
    const w=count*38+24;
    const caps=[red,'#d39b27',cobalt,'#4eafac','#ab6bad'];
    base(x+w/2,w*.56);
    rect(x,y+118,w,66,'#7898ab',6);
    for(let i=0;i<count;i++) {
      const left=x+17+38*i, top=y+random()*18;
      rect(left,top+14,28,186,glass,13);
      rect(left+3,top+75,22,93,['#a34827','#eb8853','#8d3926'],8);
      rect(left-1,top+36,30,54,'#fffefa',2);
      for(let j=0;j<7;j++)rect(left+4+j*3,top+46,1+random(),28,dark);
      rect(left-2,top,32,28,caps[i%5],5);
      rect(left-2,top,32,28,['#0d1b3c44','#ffffff60','#19233600','#03263e5b'],5);
      rect(left+3,top+5,3,17,'#ffffff67');
    }
    for(const i of [0,w-17])rect(x+i,y+100,17,420-y,white,3);
    for(const j of [y+98,y+151,493]){
      rect(x-3,j,w+6,24,gradient(0,j,0,24,['#fcffff','#e8f4f6','#8ea8b7']),5);
    }
  }
  function microscope(x) {
    base(x+197,227);
    local(x,0,0,()=>{
      // Cast pedestal and curved supporting arm.
      rect(18,501,359,20,black,7);
      rect(16,467,368,41,white,11);
      c.beginPath();
      c.moveTo(163,145);
      c.bezierCurveTo(354,98,320,290,389,446);
      c.quadraticCurveTo(401,476,370,488);
      c.lineTo(217,488);
      c.bezierCurveTo(255,344,313,196,156,216);
      c.closePath();
      c.fillStyle=gradient(197,300,169,-48,['#718892','#a2bbc2','#f9fefb','#e2eaeb','#92a9b0']);
      c.fill();
      path([[1,471],[237,462],[295,487],[3,487]],'#e5eff0');
      rect(30,478,162,20,'#3555b9',4);
      rect(97,429,78,35,metal,4);
      rect(87,425,99,15,black,5);
      rect(97,420,78,7,'#c7ffff',4);
      rect(107,371,60,35,metal);
      rect(88,369,98,16,black,4);
      rect(8,344,279,24,black,4);
      rect(26,341,190,5,'#c5dae0',3);
      rect(108,337,82,6,'#38a0c4');
      rect(260,300,24,78,black,2);
      for(const [r,color] of [[48,metal],[41,black],[27,metal],[23,black],[9,metal]]) {
        oval(312,397,r,r,gradient(312-r,397-r,2*r,2*r,color));
      }
      // Eyepieces, binocular head, rotating turret and objectives.
      for(const i of [1,0])local(141+47*i,150-20*i,-.79,()=>{
        rect(-24,-114,48,141,black,8);
        rect(-31,-139,62,47,black,6);
        rect(-31,-104,62,8,metal);
        rect(-31,-71,62,61,white,9);
      });
      rect(72,115,148,91,white,21);
      rect(85,150,119,15,cobalt,3);
      rect(93,201,101,31,black,6);
      for(const i of [-1,1,0])local(140+i*38,225,-i*.49,()=>{
        const h=i?67:93;
        rect(-18,3,36,h,metal,5);
        rect(-18,h-23,36,9,i?red:cobalt);
        rect(-10,h,20,10,black,3);
      });
      rect(68,220,145,27,black,11);
      rect(70,219,141,7,metal,4);
    });
  }
  function bottle(x,h,cap) {
    const y=519-h;
    base(x+45,58);
    rect(x,y+39,90,h-39,white,14);
    rect(x+18,y+20,54,24,white,6);
    rect(x+12,y,66,34,cap,6);
    for(let i=16;i<77;i+=5)rect(x+i,y+3,2,28,'#ffffff49');
    rect(x,y+68,90,81,'#fffff8');
    rect(x,y+68,90,12,cap);
    for(let i=0;i<6;i++)rect(x+13,y+89+i*7,20+random()*43,3,steel);
  }
  function analyzer(x) {
    base(x+331,355);
    local(x,0,0,()=>{
      rect(21,490,619,31,black,7);
      rect(0,91,661,414,['#91a7af','#d8e6e9','#f6fbfb','#d5e0e0','#8c9ca1'],24);
      rect(7,95,647,207,gradient(0,95,0,207,['#fff','#eaf1f3','#b7c8cd']),21);
      rect(5,302,651,6,steel);
      rect(19,109,418,171,['#1a394f','#336682','#203c59'],12);
      for(let i=0;i<9;i++) {
        rect(46+i*31,198,21,65,['#628d9e','#b6d2d9','#46728d'],6);
        rect(46+i*31,192,21,14,'#64baba',2);
      }
      rect(35,128,386,8,'#9bdee9');
      rect(306,135,69,69,'#6087a0',7);
      rect(317,142,46,22,'#b8e3f288',3);
      rect(336,204,8,47,metal);
      rect(26,239,404,32,'#243c53',4);
      path([[21,121],[121,121],[242,278],[142,278]],'#e5fcff22');
      path([[142,121],[179,121],[300,278],[263,278]],'#fff9ef14');
      rect(454,135,183,120,dark,8);
      rect(466,147,159,93,'#e1f3f6',2);
      rect(466,147,159,14,cobalt);
      for(let i=0;i<13;i++) rect(475+11*i,172,1,53,'#bfdbdf');
      const trace=[];
      for(let i=0;i<140;i++) {
        const peak=(p,r)=>Math.exp(-(((i-p)/r)**2));
        trace.push([476+i,220-46*peak(31,6)-15*peak(66,9)-22*peak(85,5)-8*peak(110,16)]);
      }
      path(trace,cobalt,2.8);
      for(let i=0;i<3;i++)oval(619-i*24,273,6,6,['#3baf98',steel,red][i]);
      rect(20,328,408,146,gradient(0,328,0,146,['#bbcfd4','#fcffff','#e0ebed']),7);
      rect(71,341,305,16,black,5);
      rect(72,343,303,7,steel,4);
      for(let i=0;i<14;i++)rect(477,351+i*8,144,3,steel,2);
      rect(9,480,640,8,cobalt,4);
    });
  }
  flask(105,278,86,'#20a6bdc2');
  flask(252,180,60,'#ed8041db');
  tubes(361,314,7);
  microscope(727);
  bottle(1217,218,cobalt);
  bottle(1324,175,red);
  analyzer(1490);
  tubes(2220,291,6);

  const drawers=surface(2500,465);
  band(0,465,'#506a72','#87989c','#4f666b');
  band(408,57,'#3a5056','#70858b','#758286');
  for(let i=0;i<5;i++) {
    const x=i*500;
    const colors=i%2?['#8eafaf','#b7d4d1','#abcac7']:['#cedbdc','#f7faf8','#e7efef'];
    const front=(y,h)=>{
      rect(x+3,y,494,h,gradient(x,y,30,h,colors),4);
      rect(x+5,y,490,3,'#ffffffb5');
      rect(x+6,y+h-4,488,4,'#2a4d5b31');
      rect(x+126,y+29,248,14,'#263f4c38',4);
      rect(x+126,y+20,248,15,gradient(0,y+20,0,15,['#effaff','#a3b6bf','#445863']),4);
    };
    front(0,89);
    if(i===2 || i===3)front(95,315);
    else {
      front(95,95);
      front(196,96);
      front(298,112);
    }
  }
  band(0,60,'#193d4a7a','#193d4a24','#193d4a00');

  const worktop=surface(1250,420);
  band(0,420,'#a9bfc4','#e0e9eb','#f5f8f7','#f7f8f6','#e2ebec');
  for(let i=0;i<10000;i++)
    rect(random()*1250,random()*420,random()*3,random()*2,pick(['#87999b2b','#ffffffa8']));
  band(414,6,'#fcffff','#c8d6db');

  const keyboard=surface(500,170);
  rect(0,0,500,170,'#99acb3',11);
  rect(2,2,496,161,gradient(0,0,0,161,['#edf1f3','#c2cccf']),10);
  c.font='11px Arial';
  c.textAlign='center';
  ['`1234567890-=','QWERTYUIOP[]','ASDFGHJKL;','ZXCVBNM,./',''].forEach((keys,i)=>{
    const y=8+30*i;
    let x=9;
    const key=(w,label='')=>{
      rect(x,y+3,w-3,26,'#869ba4',4);
      rect(x,y,w-3,25,'#fefffe',4);
      c.fillStyle=dark;
      c.fillText(label,x+w/2-2,y+16);
      x+=w;
    };
    if(i===4) {
      for(const w of [34,34,39,246,39,32,30,30])key(w);
    } else {
      if(i)key(i*14+27);
      for(const label of keys)key(32,label);
      key(493-x);
    }
  });
  return {lab,labWindow,instruments,drawers,worktop,keyboard};
}
