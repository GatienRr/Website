// Reusable materials for the WebGL gallery and its software renderer.
function makeHallTextures() {
  let seed = 13471;
  const rnd = () => (seed = seed * 16807 % 2147483647) / 2147483647;
  const pick = colors => colors[Math.floor(rnd()*colors.length)];
  let g;

  function surface(w, h, scale = 1) {
    const canvas = document.createElement('canvas');
    canvas.width = w * scale;
    canvas.height = h * scale;
    g = canvas.getContext('2d');
    g.scale(scale, scale);
    return canvas;
  }
  function rect(x,y,w,h,paint) {
    g.fillStyle = paint;
    g.fillRect(x,y,w,h);
  }
  function path(points,paint,width) {
    g.beginPath();
    points.forEach(([x,y]) => g.lineTo(x,y));
    if (width) {
      g.strokeStyle = paint;
      g.lineWidth = width;
      g.stroke();
    } else {
      g.fillStyle = paint;
      g.fill();
    }
  }
  function oval(x,y,rx,ry,paint,tilt=0) {
    g.fillStyle=paint;
    g.beginPath();
    g.ellipse(x,y,rx,ry,tilt,0,Math.PI*2);
    g.fill();
  }
  function blend(gradient, colors) {
    colors.forEach((v,i) => gradient.addColorStop(i / (colors.length-1),v));
    return gradient;
  }
  function ramp(x,y,w,h,...colors) {
    return blend(g.createLinearGradient(x,y,x+w,y+h), colors);
  }
  function light(x,y,r,...colors) {
    const brush = blend(g.createRadialGradient(x,y,0,x,y,r), colors);
    rect(x-r,y-r,2*r,2*r,brush);
  }

  function terrazzo() {
    rect(0,0,2000,1500,'#e1dfd7');
    const chips=['#fffef7','#bdafa4','#9d9890','#f1ede4','#cec2b4','#b0b3b0','#718186'];
    for(let i=0;i<16200;i++) {
      const x=rnd()*2000, y=rnd()*1500, r=1+rnd()**4*5.5;
      const paint=pick(chips);
      g.globalAlpha=.32+rnd()*.36;
      if(r<2) rect(x,y,r,r,paint);
      else path([[x-r,y],[x,y-r*.56],[x+r,y-.4*r],[x+.48*r,y+r],[x-.68*r,y+.7*r]],paint);
    }
    g.globalAlpha=1;
    for(let x=0;x<2000;x+=500) {
      rect(x,0,2,1500,'#837f7773');
      rect(x+2,0,2,1500,'#fffefa9e');
    }
    for(let y=0;y<1500;y+=500) {
      rect(0,y,2000,2,'#837f7773');
      rect(0,y+2,2000,2,'#ffffff8e');
    }
    // A soft-edged projection of the roof glazing, wrapping across the tile.
    for(let y=-500;y<1750;y+=500) {
      const pattern=ramp(0,y,0,500,'#fff5cd00','#fff9da69','#fffbe577','#fff5d779');
      path([[400,y+200],[1440,y+30],[1440,y+493],[400,y+663]],pattern);
    }
    rect(0,0,2000,1500,ramp(0,0,2000,0,'#58554f5e','#afd6e50c','#ffffff33','#d5ecfa12','#75675251'));
    for(const side of [0,2000]) {
      const w=side?-120:120;
      rect(side,0,w,1500,ramp(side,0,w,0,'#50463b9c','#524c440f','#624c3a00'));
    }
  }

  function skylight() {
    // Oak baffles with recessed joints, then the continuous central roof light.
    rect(0,0,2000,1500,'#967458');
    for(let i=0;i<50;i++) {
      const x=i*40;
      const oak=pick(['#ebca9a','#f7d8ac','#eed4ae','#e8c392','#fae0ba']);
      rect(x,0,34,1500,ramp(x,0,34,0,'#cb9f70',oak,oak,'#f6dfbd'));
      for(let j=0;j<82;j++) {
        rect(x+rnd()*32,rnd()*1500,.8+rnd(),30+rnd()*310,rnd()>.5?'#97573528':'#fffced52');
      }
    }
    rect(0,0,2000,1500,ramp(0,0,2000,0,'#6342246b','#fff7cc11','#fff5d644','#fff7cc11','#6444266b'));
    rect(630,0,740,1500,'#726856');
    rect(634,0,732,1500,'#fcf9eb');
    rect(648,0,704,1500,ramp(648,0,704,0,'#acbab9','#c9e6f9','#e9f9ff','#fffbed'));
    for(let y=0;y<1500;y+=500) {
      rect(648,y,704,24,ramp(0,y,0,24,'#7f908c','#aeb6af','#fffdf4','#faf9ee'));
      rect(648,y+24,704,28,ramp(0,y+24,0,28,'#71828944','#71828900'));
    }
    rect(989,0,22,1500,ramp(989,0,22,0,'#879391','#eff3ee','#fffef3'));
    for(const x of [638,1344]) rect(x,0,18,1500,'#f7f5eb');
    for(const x of [147,1840]) rect(x,0,13,1500,'#fffdee');
  }

  function pendant() {
    for(const x of [86,414]) {
      rect(x-1.6,0,3.2,182,'#293639');
      rect(x-5,0,10,14,'#323c40');
      rect(x-4,173,8,11,'#444948');
    }
    rect(20,181,460,17,ramp(20,181,0,17,'#485254','#1e282b','#343c3e'));
    g.shadowColor='#fff9cd';
    g.shadowBlur=15;
    rect(22,198,456,8,'#fffff6');
    g.shadowBlur=0;
    rect(20,181,4,24,'#222b2e');
    rect(476,181,4,24,'#222b2e');
  }

  function skyline() {
    rect(0,0,2000,1415,ramp(0,0,0,940,'#89c6eb','#addaf2','#e1eff4','#fff4d8'));
    for(let i=0;i<22;i++) {
      const x=rnd()*2000,y=120+rnd()*550;
      for(let j=0;j<12;j++) {
        oval(x+rnd()*280,y+rnd()*33,45+rnd()*140,6+rnd()*28,'#fffef714');
      }
    }
    light(1377,397,580,'#fffffff2','#fffecd73','#fffad300');
    for(let k=0;k<3;k++) {
      const ridge=[[0,1415]];
      for(let x=0;x<=2000;x+=9) {
        ridge.push([x,760+k*56+29*Math.sin(x/110+k*3)+9*Math.cos(x/45)+rnd()*6]);
      }
      path([...ridge,[2000,1415]],['#bdd0d3','#a0b7bc','#839fa2'][k]);
    }
    for(let i=0;i<6;i++) {
      const x=1190+50*i,y=593-14*i+18*Math.sin(i*2);
      path([[x-12,y],[x-3,y+1],[x,y+5],[x+7,y-1],[x+14,y-2]],'#536875',2);
    }
    // Keep the spire to the left of the wooden stage backdrop.
    drawCathedral(g,83,234,.278,.416);
    for(let j=0;j<4;j++) {
      for(let x=-100;x<2010;) {
        const w=65+rnd()*86;
        const y=951+123*j-rnd()*78;
        const roof=pick(['#b05237','#835445','#b66046','#58646c','#bd7047']);
        rect(x,y,w,235,pick(['#eac599','#f9e3ca','#b98d77','#f8e6d3']));
        rect(x+w*.6,y-78,16,42,roof);
        path([[x-3,y],[x+19,y-73],[x+w-13,y-73],[x+w+5,y]],roof);
        path([[x+w*.57,y],[x+w*.83,y-72],[x+w+5,y]],'#33302b44');
        rect(x,y,w,7,'#60382777');
        for(let i=14;i<w-10;i+=31) {
          rect(x+i,y+22,13,29,'#53636a');
          rect(x+i,y+68,13,26,'#6e746e');
        }
        x+=w;
      }
      rect(0,810,2000,605,ramp(0,810,0,605,'#cae5ec00','#c4d7e036','#e1ece91b'));
    }
  }

  function crown(x,y,size) {
    // Layer lit clusters over a cooler shaded canopy.
    for(let i=0;i<35;i++) {
      const angle=rnd()*Math.PI*2;
      const r=size*Math.sqrt(rnd());
      const u=x+r*Math.cos(angle),v=y+r*Math.sin(angle);
      const paint=pick(['#3a6950','#34645a','#578153','#487450']);
      oval(u,v,size*.36,size*.3,paint);
      for(let j=0;j<68;j++) {
        const a=rnd()*Math.PI*2;
        const d=Math.sqrt(rnd())*size*.4;
        const color=Math.sin(a)<-.3 ? pick(['#88a655','#b1c362','#789f4e']) : paint;
        oval(u+d*Math.cos(a),v+d*Math.sin(a),6+rnd()*14,5+rnd()*7,color,a);
      }
    }
  }

  function endWall() {
    skyline();
    for(let i=0;i<11;i++) crown(215*i,1280+rnd()*100,104+rnd()*90);
    crown(1930,789,254);
    crown(1930,1100,332);
    light(1377,397,1110,'#fffae964','#fff2c735','#fff5cb00');
    // Mullions flank the cathedral so the spire reads even from the far end.
    for(let x=0;x<2000;x+=400) {
      rect(x,0,400,1415,ramp(x,0,400,0,'#ddf4ff20','#f9ffff10','#f5fbfb2a'));
      path([[x,0],[x+255,0],[x,730]],'#e3f7ff28');
    }
    for(let x=0;x<=2000;x+=400) {
      rect(x-12,0,24,1415,ramp(x-12,0,24,0,'#7f9091','#273437','#202b30','#455457'));
      rect(x+12,0,3,1415,'#f9ffffa8');
    }
    for(const y of [0,180,1367]) {
      rect(0,y,2000,18,ramp(0,y,0,18,'#394950','#1a292c','#4f5c5b'));
    }
    rect(0,1385,2000,30,ramp(0,1385,0,30,'#f3dbb9','#d6ae81','#b49674'));
  }

  const floor=surface(2000,1500,.75); terrazzo();
  const ceiling=surface(2000,1500,.5); skylight();
  const lamp=surface(500,555); pendant();
  const end=surface(2000,1415); endWall();
  const slats=surface(2240,1415);
  for(let x=0;x<2240;x+=32){
    rect(x,0,32,1415,'#4d392f');
    rect(x,0,24,1415,ramp(x,0,24,0,'#e4b892','#c69b78','#ae805e'));
    rect(x,0,3,1415,'#f3d9ae');
  }
  rect(0,0,2240,1415,ramp(0,0,0,1415,'#40281c99','#ffcf9426','#361f1788'));
  light(1120,120,1050,'#fff8d6a8','#fff3bf00');
  const riser=surface(2048,60);
  rect(0,0,2048,60,ramp(0,0,0,60,'#4e372b','#9c7156','#b79374','#c19975'));
  rect(0,3,2048,5,'#ffecbb');
  const alloy=surface(240,150);
  rect(0,0,240,150,ramp(0,0,240,0,'#819197','#e3e7e8','#bac2c8','#9da6aa'));
  rect(0,0,240,150,ramp(0,0,0,150,'#28384580','#33445800','#28384530'));
  const lectern=surface(239,453,2);
  path([[146,102],[143,68],[170,20],[195,9]],'#212634',5);
  oval(196,9,13,6,'#131822',-.45);
  rect(28,108,186,340,ramp(28,0,186,0,'#34434b','#23303a','#172331'));
  rect(0,92,239,24,ramp(0,92,0,24,'#edc392','#c7a070','#9b6b46'));
  rect(4,440,231,13,'#212b35');
  rect(28,116,186,12,'#0002');
  g.font='bold 54px Arial';
  g.fillStyle='#fffbf5';
  g.fillText('GR.',68,208);
  rect(69,227,98,6,'#ff7249');
  return {floor,ceiling,lamp,window:end,slats,riser,alloy,lectern};
}


