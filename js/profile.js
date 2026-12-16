const root = document.documentElement;
const menu = document.querySelector('#menu');
const chapterLinks = [...menu.querySelectorAll('.station')];
const sections = [...document.querySelectorAll('main section')];
root.classList.add('enhanced');
const reduced = matchMedia('(prefers-reduced-motion: reduce)');
const tau = Math.PI*2;
const {sin,cos,exp,PI} = Math;
const clamp = x => Math.max(0,Math.min(1,x));
const vermilion = '#ed5428', blue = '#244cde', ink = '#17203a', paper = '#fafbff';

function prepare(canvas,w,h) {
  const scale=Math.min(2,Math.max(canvas.clientWidth<360?1.5:1,window.devicePixelRatio || 1));
  const width=Math.round(canvas.clientWidth*scale),height=Math.round(canvas.clientHeight*scale);
  if (canvas.width!==width || canvas.height!==height) {
    canvas.width=width;
    canvas.height=height;
  }
  const c=canvas.getContext('2d');
  c.setTransform(width/w,0,0,height/h,0,0);
  c.clearRect(0,0,w,h);
  c.lineCap='round';
  // Keep the labels legible when a chart is smaller than the drawing grid.
  const size=Math.max(12,Math.min(16,Math.round(10*w/canvas.clientWidth)));
  c.font=size+'px Consolas, monospace';
  function line(points,color=ink,alpha=1,weight=1) {
    c.beginPath();
    for(const [x,y] of points) c.lineTo(x,y);
    c.strokeStyle=color;
    c.lineWidth=weight;
    c.globalAlpha=alpha;
    c.stroke();
  }
  function dot(x,y,r,color=vermilion,alpha=1) {
    c.globalAlpha=alpha;
    c.fillStyle=color;
    c.beginPath();
    c.arc(x,y,r,0,tau);
    c.fill();
  }
  function label(text,x,y,color=ink,alpha=.85) {
    c.globalAlpha=alpha;
    c.fillStyle=color;
    c.fillText(text,x,y);
  }
  return {c,line,dot,label};
}
const sample=(n,fn)=>Array.from({length:n+1},(_,i)=>fn(i/n,i));

// Feed-forward graph with propagating activations.
function network({line,dot,label},p,t) {
  const layers=[5,8,7,4,2].map((n,i)=>sample(n-1,(v,j)=>[
    26+i*96+sin(t*.6+i+j)*4,143+(v-.5)*n*30+6*sin(t+j+i)
  ]));
  const pulse=(t*.9+p*2)%5;
  layers.forEach((layer,i)=>{
    if(!i) return;
    layer.forEach(([x,y],j)=>layers[i-1].forEach(([a,b],k)=>{
      const weight=.5+.5*cos(j*3+k*8+p*9+t*.35);
      line([[a,b],[x,y]],weight>.72?vermilion:blue,.07+weight*.34,.5+weight);
      const f=pulse-i+1;
      if(f>=0 && f<=1 && weight>.6) dot(a+(x-a)*f,b+(y-b)*f,2,vermilion);
    }));
  });
  layers.forEach((layer,i)=>layer.forEach(([x,y],j)=>{
    const v=exp(-3*(pulse-i)**2);
    dot(x,y,7+v*4,i===4?vermilion:blue);
    dot(x,y,5+v*3,paper);
    dot(x,y,2+v*3,(i+j)%3?vermilion:blue);
  }));
  label('x',20,284);label('ŷ',404,284);
}

// Synthetic signal, independent of patient data.
function signal({line,dot,label},p,t) {
  const scan=(t*.15+.35*p)%1;
  for(let i=0;i<21;i++)line([[20+i*20,24],[20+i*20,258]],blue,.12);
  for(let i=0;i<12;i++)line([[20,28+i*20],[420,28+i*20]],blue,.12);
  for(let j=0;j<15;j++){
    const points=sample(220,x=>{
      const g=(mu,s)=>exp(-((x-mu)**2)/s);
      const v=165*g(.2+.018*sin(t+j*.15),.0014)+29*g(.35,.0008)+45*g(.48,.0019)+42*g(.62,.0011)+32*g(.81,.008);
      return [20+400*x,250-j*4-v*(.92+.08*sin(t+x*8))+sin(t+j+x*60)*1.5];
    });
    line(points,j===0?vermilion:blue,j===0?1:.42,j===0?2.5:1);
    if(!j)dot(...points[Math.floor(scan*220)],5,vermilion);
  }
  line([[20+400*scan,23],[20+400*scan,260]],vermilion,.8);
  ['Alb','α₁','α₂','β','γ'].forEach((v,i)=>label(v,[88,152,205,265,341][i],279));
}

function archive({line,dot,label,c},p,t) {
  const events=[['1931–40','Cartan’s lectures'],['1952','Intégration'],['2009','IRMA'],['2014','Inventory'],['2021','PhD']];
  const active=Math.round(p*4);
  for(let i=4;i>=0;i--){
    c.save();
    c.translate(118+i*44,98+Math.abs(active-i)*5+3*sin(t+i));
    c.rotate((i-2)*.13+.03*sin(t*.4+i));
    c.fillStyle=paper;c.globalAlpha=1;c.fillRect(-65,-76,130,157);
    line([[-65,-76],[65,-76],[65,81],[-65,81],[-65,-76]],blue,.8);
    label(['∫','Σ','∂','∀','∃'][i],42,-53,vermilion);
    for(let j=0;j<10;j++){
      const count=Math.floor(15*(1+sin(j*3+i)))+46;
      line(sample(count,(u,k)=>[-52+k*1.35,-42+j*11+2*sin(k*1.4+j)+sin(k*3+j)]),ink,.45,.85);
    }
    c.restore();
  }
  line([[22,220],[418,220]],blue,.6);
  events.forEach(([year],i)=>{
    dot(32+94*i,220,i===active?6:3,i===active?vermilion:blue);
    label(year,14+94*i,245,i===active?vermilion:ink);
  });
  const x=32+376*p;
  dot(x,220,10,vermilion,.18);
  c.textAlign='center';label(events[active][1],220,279,vermilion);c.textAlign='left';
}

const entries=[...document.querySelectorAll('#expose .volume')];
const years=entries.map(a=>a.querySelector('.date').textContent.match(/20\d\d/)?.[0] || '…');
const plotStep=357/(entries.length-1);
function bibliography({c,line,dot,label},p,t,index) {
  const coords=years.map((y,i)=>[59+i*plotStep, y==='…'?24:227-(Number(y)-2016)*17]);
  for(let y=2016;y<=2026;y+=2) {
    const top=227-(y-2016)*17;
    line([[50,top],[423,top]],blue,.15);
    label(y,8,top+4,blue,.85);
  }
  label("TBA",8,28,ink);
  const groups={0:'History',6:'Medicine',11:'Talks'};
  let nextLabel=0;
  coords.forEach(([x,y],i)=>{
    const color=i===index?vermilion:blue;
    const r=i===index?7:4;
    line([[x,249],[x,y]],color,i===index?1:.5,i===index?3:1.4);
    if(i===index)dot(x,y,13+sin(t*3)*4,vermilion,.17);
    dot(x,y,r,color);
    if(groups[i]){
      const start=Math.max(x-5,nextLabel);
      label(groups[i],start,274);
      nextLabel=start+c.measureText(groups[i]).width+10;
    }
  });
}

const graphics=[network,descent,signal,archive,bibliography];
const names=['Neural network','Gradient descent','Simulated electrophoresis','Archival timeline','Publications & talks'];

// Preserve a keyboard-accessible link from each publication mark to its reference.
const chart=document.querySelector('#expose canvas');
const plot=document.createElement('div');
plot.className='plot';
chart.before(plot);
plot.append(chart);
const output=document.createElement('output');
plot.append(output);
entries.forEach((entry,i)=>{
  const link=document.createElement('a');
  const title=entry.querySelector('h4').textContent;
  link.href='#'+entry.id;
  link.setAttribute('aria-label',title);
  link.style.left=(59+i*plotStep)/440*100+'%';
  link.style.width=plotStep/440*100+'%';
  link.onmouseenter=link.onfocus=()=>output.textContent=title;
  link.onmouseleave=link.onblur=link.onclick=()=>output.textContent='';
  plot.append(link);
});

const scenes=[...document.querySelectorAll('.chapter')].map((node,i)=>{
  const canvas=node.querySelector('canvas');
  const legend=node.querySelector('.legend');
  const counter=document.createElement('span');
  legend.append(names[i],counter);
  counter.textContent='Fig. 0'+(i+1);
  return {node,canvas,i,progress:0,index:0,counter,visible:false};
});


function illustrate(i,canvas,p,time,index){
  if (canvas.clientWidth) graphics[i](prepare(canvas,440,292),p,time,index);
}
for (const scene of scenes) illustrate(scene.i,scene.canvas,.4,2,0);
