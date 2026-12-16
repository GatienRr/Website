function strasbourgBrushes(c) {
  function rect(x,y,w,h,paint) {
    c.fillStyle=paint;
    c.fillRect(x,y,w,h);
  }
  function path(points,paint,width) {
    c.beginPath();
    points.forEach(([x,y])=>c.lineTo(x,y));
    if(width) {
      c.lineWidth=width;
      c.strokeStyle=paint;
      c.stroke();
    } else {
      c.fillStyle=paint;
      c.fill();
    }
  }
  function oval(x,y,rx,ry,paint,tilt=0) {
    c.beginPath();
    c.ellipse(x,y,rx,ry,tilt,0,Math.PI*2);
    c.fillStyle=paint;
    c.fill();
  }
  return {rect,path,oval};
}

// The camera tracks the sandstone tip at (1000,185).
function drawStrasbourg(canvas) {
  canvas.width=2000;
  canvas.height=1500;
  const c=canvas.getContext('2d',{alpha:false});
  const {rect,path,oval}=strasbourgBrushes(c);
  let seed=34145;
  const random=()=>(seed=seed*16807%2147483647)/2147483647;
  const pick=a=>a[Math.floor(random()*a.length)];

  // White storks glide with neck and legs stretched out. Vary the bank
  // independently of the body's pitch to give the flock some depth.
  function stork(x,y,size,pitch,bank) {
    c.save();
    c.translate(x,y);
    c.scale(size,size);
    c.rotate(pitch);
    const white='#fffdf3', shadow='#c4d6dc', black='#202d3f', red='#d54424';
    function wing(scale,far) {
      c.save();
      c.scale(1,scale);
      c.fillStyle=far?'#374860':black;
      c.fill(new Path2D(`M-18 -6 Q-25 -27 -16 -68
        Q-12 -90 -4 -106 Q-2 -104 -4 -83
        Q4 -114 12 -118 Q15 -116 9 -88
        Q24 -121 32 -121 Q34 -118 22 -90
        Q41 -117 49 -115 Q50 -110 34 -87
        Q55 -108 63 -104 Q62 -98 42 -78
        Q62 -89 67 -85 Q66 -80 45 -68
        Q58 -71 58 -66 L41 -56 Q51 -55 40 -46
        Q45 -40 37 -34 Q41 -26 33 -21 L30 -8 L19 0Z`));
      c.fillStyle=far?shadow:white;
      c.fill(new Path2D('M-25 -2 Q-15 -19 -20 -48 Q-23 -70 -9 -86 L-7 -74 L3 -78 L1 -69 L14 -72 L8 -60 L24 -63 L16 -53 L28 -53 L19 -44 L25 -40 L18 -34 Q30 -22 22 -5 L8 3Z'));
      c.fillStyle=far?'#9fb5c4':'#e2eaeb';
      c.fill(new Path2D('M-3 -57 Q-14 -24 13 -7 L21 -4 Q12 -13 12 -27 L6 -23 L7 -36 L0 -33Z'));
      c.restore();
    }
    wing(-bank,true);
    path([[16,4],[97,9],[111,8]],'#aa3927',3.3);
    path([[16,6],[96,15],[107,16]],red,3.8);
    c.fillStyle=white;
    c.fill(new Path2D('M-85 -15 Q-80 -25 -69 -18 C-58 -11 -37 -11 -20 -12 Q2 -18 25 -4 L48 -2 L43 12 L22 9 Q-9 19 -28 3 C-41 -3 -59 -7 -76 -9 Q-83 -9 -85 -15Z'));
    c.fillStyle=shadow;
    c.fill(new Path2D('M-62 -10 L-27 -3 Q-5 8 40 6 L43 12 L22 9 Q-8 19 -28 3Z'));
    path([[-81,-17],[-124,-11],[-81,-11]],red);
    oval(-77,-15,3.7,2.4,black,-.14);
    wing(.57+bank*.5,false);
    c.restore();
  }

  function sky() {
    const blue=c.createLinearGradient(0,0,0,965);
    blue.addColorStop(0,'#83bee9');
    blue.addColorStop(.52,'#c4e6f4');
    blue.addColorStop(.89,'#ffefd2');
    blue.addColorStop(1,'#ffccaf');
    rect(0,0,2000,1500,blue);
    const glow=c.createRadialGradient(826,503,92,826,503,510);
    glow.addColorStop(0,'#fffcdef2');
    glow.addColorStop(.34,'#fff6d98c');
    glow.addColorStop(1,'#fff6d900');
    rect(0,0,2000,1040,glow);
    oval(826,503,124,124,'#fffce9');
    function cloud(x,y,w,h) {
      c.save();
      c.translate(x,y);
      c.scale(w,h);
      c.fillStyle='#fffcf0ce';
      c.fill(new Path2D('M0 0 Q.03 -.11 .16 -.13 Q.18 -.42 .29 -.35 Q.34 -.76 .4 -.6 C.48 -1.32 .62 -.91 .64 -.45 Q.74 -.67 .79 -.2 Q.84 -.23 1 0 Z'));
      path([[.11,0],[.6,-.13],[.52,-.32],[.69,-.21],[.72,-.34],[.78,-.16],[.82,-.17],[1,0]],'#c5dfeb80');
      oval(.3,.06,.36,.025,'#fffdf391');
      oval(.84,.15,.25,.033,'#fffdf3b3');
      c.restore();
    }
    cloud(1280,212,406,38);
    cloud(164,355,537,100);
    cloud(1170,631,812,174);
    cloud(1318,674,368,62);
    cloud(278,707,572,98);
    for(let i=0;i<32;i++) {
      oval(random()*2000,677+random()*140,30+random()*240,1+random()*5,'#fffef47a');
    }
    stork(1250,350,.98,-.055,.61);
    stork(1420,462,.62,.06,.32);
    stork(1215,516,.41,.13,.86);
  }

  function city() {
    for(const [i,color] of ['#c5ced5','#a5b8c5','#7898ad'].entries()) {
      const ridge=[[0,1500]];
      for(let x=0;x<=2000;x+=8) {
        ridge.push([x,852+49*i+26*Math.sin(x/107+i)+8*Math.cos(x/44+3*i)+random()*5]);
      }
      path([...ridge,[2000,1500]],color);
    }
    function house(x,y,w,h) {
      const roof=pick(['#c96245','#ad5440','#d47353','#496882','#b33f2a']);
      const plaster=pick(['#ffdbab','#f4ac87','#ffeac6','#ffcc96','#fde3d6']);
      const gable=random()>.65;
      const right=gable ? .58 : .79;
      rect(x,y,w,h*3,plaster);
      path([[x-2,y],[x+w*.21,y-h],[x+w*right,y-h],[x+w+2,y]],roof);
      path([[x+w*right,y-h],[x+w+2,y],[x+w*(right*2-1),y]],gable?plaster:'#27334c66');
      rect(x,y,w,.08*h,'#4e324875');
      rect(x+w*.3,y-h*1.17,w*.075,h*.35,'#9b6158');
      rect(x+w*.29,y-h*1.18,w*.1,h*.07,'#ffdfaf');
      for(let i=0;i<3;i++) {
        const u=x+w*(.12+i*.27);
        for(let j=0;j<2;j++)rect(u,y+h*(.18+j*.51),w*.1,h*.32,'#323d54');
        if(i>0 && gable)continue;
        const d=u+w*.12;
        path([[d,y-h*.33],[d,y-h*.52],[d+w*.05,y-h*.67],[d+w*.1,y-h*.52],[d+w*.1,y-h*.33]],'#ffdfa9');
        rect(d+w*.023,y-.5*h,w*.055,h*.17,'#483c48');
      }
      if(gable) {
        rect(x+w*(right-.05),y-.43*h,w*.1,h*.29,'#5d4c50');
        path([[x+w*(right*2-1),y],[x+w*right,y-h],[x+w,y]],'#9f4f3d',w*.038);
        if(w>75) {
          for(let j=0;j<3;j++) {
            const v=y+h*(.6*j+.05);
            rect(x,v,w,.042*h,'#804545');
            rect(x+w*(.05+j*.41),y,.025*w,h*1.67,'#804545');
          }
          path([[x+.05*w,y],[x+w*.46,y+h*.63],[x+w*.87,y]],'#804545',w*.022);
        }
      }
    }
    const mist=c.createLinearGradient(0,875,0,1190);
    mist.addColorStop(0,'#e1f1f800');
    mist.addColorStop(.24,'#e1f1f846');
    mist.addColorStop(1,'#ffdea126');
    for(let row=0;row<8;row++) {
      const scale=22+2.6*row*row;
      for(let x=-100;x<2000;) {
        const w=scale*(.73+random()*.66);
        const y=971+10.7*row*row+random()*scale*.4;
        if(random()>.65) {
          oval(x,y,w*.55,w*.53,'#426d6c');
          for(let j=0;j<6;j++) {
            const angle=j*.62+2.6;
            oval(x+.36*w*Math.cos(angle),y+.32*w*Math.sin(angle),w*.25,w*.22,j<4?'#75a782':'#527e6b');
          }
        }
        house(x,y,w,w*(.44+random()*.22));
        x+=w*.95;
      }
      if(row<7)rect(0,875,2000,625,mist);
    }
  }

  sky();
  city();
  drawCathedral(c,1000,185,1);
}

// Shared by the entrance and the two windows. The stage wall's texture
// stretches horizontally in the room, hence the independent scale factors.
function drawCathedral(c,tipX,tipY,sx,sy=sx) {
  const {rect,path,oval}=strasbourgBrushes(c);
  c.save();
  c.translate(tipX,tipY);
  c.scale(sx,sy);
  c.translate(-1000,-185);
  // The west front, with a single octagonal tower over the north aisle.
  const light='#ffce97',sun='#ef9f70',pink='#c66d56',red='#a25245';
  const shade='#79444a',cool='#533848',dark='#292d46';
  function moulding(x,y,w,h) {
    rect(x,y,w,h,shade);
    rect(x-2,y,w+4,h*.3,light);
    rect(x,y+h*.28,w,h*.36,pink);
    rect(x+2,y+h*.66,w-4,h*.1,sun);
  }
  function lancet(x,y,w,h,paint) {
    c.beginPath();
    c.moveTo(x-w/2,y+h);
    c.lineTo(x-w/2,y+w);
    c.quadraticCurveTo(x-w/2,y+w*.42,x,y);
    c.quadraticCurveTo(x+w/2,y+w*.42,x+w/2,y+w);
    c.lineTo(x+w/2,y+h);
    c.fillStyle=paint;
    c.fill();
  }
  function pinnacle(x,y,w,h) {
    path([[x-w/2,y],[x,y-h],[x+w/2,y]],shade);
    path([[x-w/2,y],[x,y-h],[x-w*.1,y]],sun);
    path([[x-w/2,y],[x,y-h]],light,1.8);
    for(let i=1;i<6;i++) {
      const dx=w*i/12;
      const dy=y-h+h*i/6;
      for(const side of [-1,1]) {
        const a=x+dx*side;
        path([[a,dy+5],[a+side*w*.17,dy-4],[a,dy-2]],side<0?pink:shade);
      }
    }
    rect(x-1.6,y-h-7,3.2,12,shade);
    oval(x,y-h,3,2,pink);
    moulding(x-w*.62,y-5,w*1.24,8);
  }
  function facade() {
    // The slate roof recedes behind the terrace.
    path([[1360,1350],[1604,1080],[2270,1210],[2270,1950],[1360,1950]],'#566783');
    path([[1360,1350],[1604,1080],[1710,1350]],'#364961');
    rect(1360,1348,910,602,shade);
    for(let i=0;i<15;i++) {
      const x=1632+43*i,y=1126+8*i;
      for(let j=0;j<2;j++) {
        rect(x+17*j,y+j*96,13,28,'#a2b1ad');
        rect(x+17*j+3,y+3+j*96,8,22,'#293245');
      }
      rect(x-20,1348,42,602,red);
      lancet(x,1360,33,277,cool);
      pinnacle(x-21,1350,21,79);
    }
    rect(855,1105,613,845,pink);
    rect(855,1105,374,845,sun);
    rect(1204,1153,232,797,red);
    rect(1094,1153,266,797,cool);
    for(let i=0;i<16;i++) {
      const x=874+i*37;
      if(i>5&&i<13)continue;
      lancet(x,1150,30,198,shade);
      lancet(x+3,1157,21,191,dark);
      rect(x,1192,4,162,pink);
      oval(x+1,1183,5,7,sun);
      rect(x-16,1163,4,787,light);
      moulding(x-18,1340,37,11);
      lancet(x,1362,30,272,shade);
      lancet(x+3,1369,21,265,dark);
      rect(x,1392,4,242,pink);
    }
    const cx=1227,cy=1430;
    for(let i=-3;i<=3;i++) {
      if(Math.abs(i)<2)continue;
      const x=cx+i*34;
      lancet(x,1141,31,158,pink);
      lancet(x,1153,19,143,dark);
      rect(x-14,1168,3,121,light);
    }
    for(const [r,paint] of [[56,red],[50,light],[45,'#29496c']])oval(cx,1196,r,r,paint);
    c.save();
    c.translate(cx,1196);
    for(let i=0;i<12;i++){
      c.rotate(Math.PI/6);
      rect(-1.6,32,3.2,9,light);
    }
    path([[-19,-11],[0,0],[24,-21]],light,3);
    oval(0,0,5,5,sun);
    c.restore();
    for(const [r,paint] of [[178,sun],[168,shade],[154,pink],[148,dark],[119,light],[112,red],[108,dark]]) {
      oval(cx,cy,r*.9,r,paint);
    }
    c.save();
    c.translate(cx,cy);
    c.scale(.9,1);
    for(let i=0;i<16;i++) {
      c.rotate(Math.PI/8);
      oval(0,-95,17,26,sun);
      oval(0,-95,12,21,'#405575');
      path([[-8,-81],[0,-30],[8,-81]],'#6c8ca2');
      rect(-3,-74,6,56,sun);
      oval(0,-133,7,9,red);
    }
    c.restore();
    oval(cx,cy,32,36,pink);
    oval(cx,cy,25,29,dark);
    moulding(852,1635,624,20);
    moulding(852,1111,624,20);
    for(let i=0;i<40;i++) {
      rect(862+i*15,1081,5,30,red);
      oval(865+i*15,1097,3.8,4.2,sun);
    }
    moulding(855,1078,615,9);
    for(const x of [859,1052,1092,1364,1430,1460]) {
      rect(x-15,1105,30,845,shade);
      rect(x-15,1105,16,845,sun);
      for(let i=0;i<3;i++)rect(x-14+i*10,1105,3,845,light);
      pinnacle(x,1215,38,151);
      pinnacle(x,1115,28,77);
    }
  }

  function tower() {
    rect(884,708,232,366,shade);
    rect(884,708,149,366,pink);
    rect(925,708,91,366,sun);
    // Recessed windows, with daylight visible through the tracery.
    for(const [x,w] of [[902,41],[962,79],[1037,61],[1087,35]]) {
      lancet(x,727,w,323,cool);
      lancet(x+3,739,w*.78,303,dark);
      const pane=w*.26;
      for(const side of [-1,1]) {
        const a=x+3+side*w*.17;
        lancet(a,776,pane,221,'#aac1c6');
        lancet(a+1,790,pane*.73,187,'#ffebc1');
      }
      oval(x+3,769,w*.104,10,pink);
      rect(x-1,795,4,215,red);
      path([[x-w/2,814],[x-w/2,762],[x,714],[x+w/2,762],[x+w/2,814]],light,3);
    }
    rect(885,993,230,85,red);
    for(const y of [993,1011,1045,1061])moulding(880,y,240,12);
    for(const x of [921,1005,1070]) {
      rect(x-7,727,14,344,shade);
      rect(x-6,727,7,344,light);
      for(const y of [809,889,960,1031])moulding(x-9,y,18,8);
      pinnacle(x,760,19,66);
    }
    for(const [x,w,tip] of [[885,37,679],[1115,36,677],[1022,40,744]]) {
      rect(x-w/2,tip,w,1085-tip,shade);
      rect(x-w/2,tip,w*.52,1085-tip,pink);
      for(let j=0;j<5;j++) {
        const a=x-w/2+j*w*.24;
        rect(a,tip,3,1085-tip,j<3?light:sun);
      }
      for(let y=tip;y<1081;y+=44) {
        moulding(x-w*.58,y,w*1.16,7);
        lancet(x,y+9,w*.2,33,cool);
      }
      pinnacle(x,tip,w*.8,91);
      for(const side of [-1,1])pinnacle(x+side*w*.46,tip+27,11,52);
    }
    moulding(890,695,220,17);
  }

  function spire() {
    // Nested ribs leave real sky between the sandstone arches.
    const radius=y=>12+(y-276)*.176;
    const ribs=[-1,-.72,-.18,.46,.88,1];
    for(let i=0;i<ribs.length-1;i++) {
      for(let j=0;j<10;j++) {
        const y=276+42*j;
        const a=ribs[i],b=ribs[i+1];
        const x=1000+radius(y+42)*a;
        const w=radius(y+42)*(b-a);
        const mid=1000+radius(y)*(a+b)/2;
        path([[x,y+41],[mid,y+1],[x+w,y+41],[x,y+41]],shade,5);
        path([[x,y+41],[mid,y+1],[x+w,y+41]],i<2?light:pink,2.4);
        if(w>16) {
          const center=1000+radius(y+31)*(a+b)/2;
          oval(center,y+29,w*.18,8,red);
          oval(center+1,y+29,w*.105,5,'#e1ddc8');
        }
      }
    }
    for(const a of ribs) {
      const x=y=>1000+radius(y)*a;
      path([[x(273),273],[x(700),700]],a<.4?red:cool,8);
      path([[x(273)-2,273],[x(700)-2,700]],a<0?sun:pink,4);
      path([[x(273)-3,273],[x(700)-3,700]],light,1.5);
      for(let y=292;y<700;y+=14) {
        const u=x(y);
        const d=a<0?-1:1;
        path([[u,y+6],[u+d*8,y-6],[u,y-2]],a<0?pink:shade);
        oval(u+d*6,y-5,2.4,2,a<0?sun:red);
      }
    }
    for(let y=276;y<700;y+=42) {
      const w=radius(y)+5;
      moulding(1000-w,y-5,2*w,7);
    }
    for(const a of ribs) {
      const x=1000+radius(694)*a;
      pinnacle(x,695,18,57);
    }
    path([[1000,185],[1005,220],[995,220]],shade);
    path([[1000,185],[999,220],[995,220]],sun);
    oval(1000,219,7,7,shade);
    oval(998,217,4,4,sun);
    path([[1000,221],[1020,276],[980,276]],shade);
    path([[1000,221],[997,276],[980,276]],pink);
    for(let i=0;i<4;i++) {
      const w=8+i*5;
      moulding(1000-w,229+i*14,w*2,7);
    }
  }
  facade();
  tower();
  spire();
  c.restore();
}
