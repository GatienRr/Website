// One repeatable atlas of thirty alcoves, seen from either side of the aisle.
(() => {
  const cream=['#fffdf4','#f4f2ec','#eae6da','#faf9f5','#deddd7','#f8f2e7','#f3f5f4'];
  const stone=['#e3ddd2','#c6bfb4','#a6b0ae','#ece9df','#dbd2c2'];
  const dark=['#162741','#273347','#193852','#233a45','#254944'];
  const accents=['#244cde','#f85931','#137177','#edae29','#afc6e7','#e8ada5','#afc8b3'];
  const groups=[
    ['Analysis','Topology','Geometry','Algebra','Éléments','Logic'],
    ['Machine Learning','Neural Networks','Intelligence','Optimization','Algorithms'],
    ['Data Science','Statistics','Probability','Information','Modelling'],
    ['Bourbaki','H. Cartan','A. Weil','M. Fréchet','J. Leray'],
    ['Archives','History of Science','Manuscripts','Essais','Correspondence'],
    ['Biology','Research','Signals','Biostatistics','Health Data','Medicine']
  ];
  const navy='#172b44';
  const blue='#244cde';
  const inverse=new Set([...dark,blue,'#137177','#f85931']);

  function paintWall(canvas) {
    canvas.width=2800;
    canvas.height=1680;
    const c=canvas.getContext('2d',{alpha:false});
    let seed=12654;
    const rand=()=> (seed=seed*16807%2147483647)/2147483647;
    const pick=arr=>arr[Math.floor(rand()*arr.length)];

    function rect(x,y,w,h,fill) {
      c.fillStyle=fill;
      c.fillRect(x,y,w,h);
    }
    function fade(x,y,w,h,stops) {
      const g=c.createLinearGradient(x,y,x+w,y+h);
      for(const [p,color] of stops)g.addColorStop(p,color);
      return g;
    }
    function ellipse(x,y,rx,ry,angle,fill) {
      c.fillStyle=fill;
      c.beginPath();
      c.ellipse(x,y,rx,ry,angle,0,Math.PI*2);
      c.fill();
    }
    function type(text,x,y,font,color,width) {
      c.textBaseline='middle';
      c.font=font;
      c.fillStyle=color;
      c.fillText(text,x,y,width);
    }

    // Jacket design and proportions stay consistent within each series.
    function binding(x,base,w,h,color,design,title,n) {
      c.save();
      c.translate(x,base-h);
      rect(0,-1,w,h+1,'#42312339');
      rect(0,0,w,h,color);
      const ink=inverse.has(color)?'#fcfaf0':navy;
      const accent=inverse.has(color)?'#f9f8f0':design===0?blue:ink;
      const num=String(n).padStart(2,'0');
      if(design===0 || design===3) {
        type(num,w*.16,15,'600 '+Math.min(17,w*.55)+'px Arial',accent,w*.7);
        rect(0,29,w,design===3?1:3,accent);
      }
      if(design===2 && w>28) {
        rect(0,0,w,31,ink);
        ellipse(w*.5,15,7,7,0,color);
      }
      c.save();
      c.rotate(Math.PI/2);
      const offset=design===1?10:39;
      const fontSize=Math.min(w*.61,design===1?21:17);
      const face=design===1?'Georgia':design===0?'bold Arial':'Arial';
      type(design===3?title.toUpperCase():title,offset,-w*.49,
        (face==='bold Arial'?'bold ':'')+fontSize+'px '+face.replace('bold ',''),ink,h-offset-40);
      c.restore();
      if(design===2 && w>29) {
        type(num,w*.2,h-15,'bold 15px Arial',ink,w*.6);
      } else if(design===3) {
        for(let i=0;i<3;i++)rect(w*.32,h-23+i*4,w*.36,2,ink);
      } else {
        const d=Math.min(w*.15,6);
        ellipse(w*.5,h-16,d,d,0,accent);
        if(design===1)ellipse(w*.5,h-16,d*.55,d*.55,0,color);
      }
      rect(0,0,w,h,fade(0,0,w,0,[[0,'#2b241863'],[.065,'#4938270c'],[.17,'#ffffff27'],
        [.64,'#ffffff00'],[.9,'#17182a07'],[1,'#23190768']]));
      c.restore();
    }

    function upright(start,end,base,family,highlight) {
      let x=start;
      while(end-x>16) {
        const color=pick([pick(cream),pick(cream),pick(stone),pick(dark),highlight]);
        const size=21+rand()*27, h=143+rand()*90, design=Math.floor(4*rand());
        const number=pick([1,1,2,2,3,4]);
        const offset=Math.floor(rand()*family.length);
        for(let n=0;n<number && end-x>16;n++){
          const w=Math.min(size,end-x);
          binding(x,base,w,h-rand()*3,color,design,family[(n+offset)%family.length],n+1);
          x+=w+1.6;
        }
      }
    }

    function stack(x,y,w,family,highlight) {
      const count=3+Math.floor(rand()*3);
      for(let j=0;j<count;j++){
        const span=w-rand()*18-8, thick=20+rand()*17;
        c.save();
        c.translate(x+span+rand()*7,y);
        c.rotate(-Math.PI/2);
        binding(0,0,thick,span,pick([pick(cream),pick(stone),pick(dark),highlight]),j%4,pick(family),j+1);
        c.restore();
        y-=thick+2;
      }
    }

    function planter(x,y,broad) {
      const greens=['#274f43','#536d4e','#708a57','#58774e','#335e50','#859661'];
      c.save();
      c.translate(x,y);
      ellipse(0,-3,75,5,0,'#62554442');
      // Curved stems with paired foliage. Dark leaves sit behind the lighter tips.
      for(let i=0;i<7;i++){
        const dx=(i-3)*23+rand()*13-7;
        const dy=53+rand()*55+(3-Math.abs(i-3))*10;
        const lean=dx*.26;
        const leaf=pick(greens);
        c.strokeStyle=leaf;c.lineWidth=2;
        c.beginPath();c.moveTo(0,-55);
        c.quadraticCurveTo(lean,-65-dy*.7,dx,-65-dy);c.stroke();
        for(let j=1;j<=4;j++){
          const a=j/4,b=1-a;
          const cx=2*b*a*lean+a*a*dx;
          const cy=-65-(1.4*b*a+a*a)*dy;
          const dir=(j+i)%2?1:-1;
          const angle=dir*(.55+rand()*.65)+dx*.007;
          c.save();c.translate(cx,cy);c.rotate(angle);
          const length=(broad?23:14)+rand()*8;
          ellipse(0,-length*.8,broad?11:6,length,0,leaf);
          rect(-.5,-length*1.6,1,length*1.6,'#f3edc134');
          c.restore();
        }
      }
      const colors=broad?['#a75d44','#e9a485','#d38b65','#9f6047']:['#c4bcb0','#fffaf0','#eeeae2','#b2aea8'];
      c.fillStyle=fade(-50,0,100,0,colors.map((v,i)=>[i/3,v]));
      c.beginPath();
      c.moveTo(-50,-68);c.lineTo(50,-68);c.lineTo(39,-7);
      c.quadraticCurveTo(38,0,31,0);c.lineTo(-31,0);
      c.quadraticCurveTo(-38,0,-39,-7);c.closePath();c.fill();
      rect(-52,-74,104,10,c.fillStyle);rect(-50,-64,100,2,'#64514034');
      c.restore();
    }

    for(let row=0;row<6;row++) {
      const y=row*280,base=y+254;
      for(let bay=0;bay<5;bay++) {
        const left=bay*560;
        const slot=5*row+bay;
        const family=groups[(bay+3*row)%groups.length];
        const highlight=accents[(bay*3+row)%accents.length];
        rect(left,y,560,280,fade(0,y,0,254,[[0,'#f9edda'],[.19,'#ecddc4'],[.7,'#cbbda7'],[1,'#ad9e89']]));
        for(let k=0;k<110;k++)rect(left+rand()*560,y,1,254,'#9b795514');
        rect(left+12,y+1,536,5,'#fffdf4');
        const a=left+18,b=left+542;
        if([3,5,12,19,21,28].includes(slot)) {
          const center=a+114+rand()*285;
          upright(a,center-105,base,family,highlight);
          upright(center+105,b,base,family,highlight);
          planter(center,base,slot%2===0);
        } else if(slot%3===1 || slot%7===0) {
          const pile=slot%2?a+8:b-206;
          if(slot%2)upright(a+215,b,base,family,highlight);
          else upright(a,b-215,base,family,highlight);
          stack(pile,base,194,family,highlight);
        } else if(slot%4===2) {
          upright(a,b-114,base,family,highlight);
          c.save();c.translate(b-44,base);c.rotate(-.295);
          binding(0,0,38,202,pick(cream),1,pick(family),1);c.restore();
        } else {
          upright(a,b,base,family,highlight);
        }
        rect(left,y,560,254,fade(left,0,560,0,[[0,'#2e241866'],[.11,'#211b1000'],
          [.91,'#211b1000'],[1,'#2e241866']]));
        rect(left,y,560,254,fade(0,y,0,254,[[0,'#fff7cf36'],[.27,'#fff4c100'],
          [.9,'#30241600'],[1,'#362a1b5b']]));
      }
    }
    return canvas;
  }

  window.makeBayTexture=()=>paintWall(document.createElement('canvas'));
})();

// The GPU renderer and software fallback share the same four cuts of pale oak.
function makeShelfOak() {
  const wood=document.createElement('canvas');
  wood.width=1024;
  wood.height=512;
  const ctx=wood.getContext('2d');
  const strips=[
    ['#f4e3bf','#ead2aa','#e6caa0','#dfc299'],
    ['#ddbf98','#f2dcba','#ecd1a9','#dfc49f'],
    ['#bea787','#d4b992','#e8d0ac','#edd9b8'],
    ['#b19b7c','#cfb795','#e3c9a2','#f6dfb9']
  ];
  let seed=444;
  const random=()=> (seed=seed*16807%2147483647)/2147483647;
  strips.forEach((colors,i)=>{
    const y=128*i;
    const stain=ctx.createLinearGradient(0,y,0,y+128);
    colors.forEach((color,n)=>stain.addColorStop(n/(colors.length-1),color));
    ctx.fillStyle=stain;
    ctx.fillRect(0,y,1024,128);
    for(let n=0;n<460;n++){
      const left=random()*1024,top=y+random()*124;
      ctx.strokeStyle=random()>.5?'#fffbdd35':'#94633020';
      ctx.lineWidth=.5+random()*1.7;
      ctx.beginPath();ctx.moveTo(left,top);
      ctx.quadraticCurveTo(left+49,top+random()*4,left+random()*264,top);
      ctx.stroke();
    }
  });
  // Recessed diffuser in the lower face.
  ctx.fillStyle='#fffef6';
  ctx.fillRect(0,418,1024,25);
  return wood;
}
