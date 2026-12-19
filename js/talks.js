// City centres, not venue addresses. Geometry comes from the bundled
// Natural Earth outlines so the atlas also works from file:// without tiles.
function mountTalkAtlas(screen,events){
  const places={
    'Marseille':[5.37,43.30,'France'],
    'Paris':[2.35,48.86,'France'],
    'Lille':[3.06,50.63,'France'],
    'Reims':[4.03,49.26,'France'],
    'Strasbourg':[7.75,48.58,'France'],
    'Grenoble':[5.72,45.19,'France'],
    'Wuppertal':[7.15,51.26,'Germany'],
    'Edinburgh':[-3.19,55.95,'Scotland'],
    'Xi’an':[108.94,34.34,'China'],
    'Utrecht':[5.12,52.09,'Netherlands'],
    'Nancy':[6.18,48.69,'France'],
    'Seville':[-5.99,37.39,'Spain'],
    'Brussels':[4.35,50.85,'Belgium'],
    'Aarhus':[10.21,56.16,'Denmark']
  };
  const mercator=lat=>-180/PI*Math.log(Math.tan(PI/4+lat*PI/360));
  const cities=Object.entries(places).map(([name,[lon,lat,country]])=>({
    name,x:lon,y:mercator(lat),country,scale:country==='China'?11:28
  }));
  const atlas=document.createElement('div');
  atlas.className='talk-atlas';
  atlas.hidden=true;
  const canvas=document.createElement('canvas');
  canvas.width=1280;
  canvas.height=960;
  let density=2,shownWidth=null;
  canvas.setAttribute('role','img');
  const c=canvas.getContext('2d',{alpha:false});
  const axis=document.createElement('nav');
  axis.className='talk-years';
  axis.setAttribute('aria-label','Talks by year, newest first');
  const points=[];
  let row;
  for(const [i,event] of events.entries()){
    if(event.year!==events[i-1]?.year){
      row=document.createElement('div');
      row.dataset.year=event.year;
      axis.append(row);
    }
    const dot=document.createElement('a');
    dot.href='#'+event.id;
    dot.title=event.short;
    dot.setAttribute('aria-label',event.short);
    row.append(dot);
    points.push(dot);
    event.place=cities.find(city=>city.name===event.city);
  }
  atlas.append(canvas,axis);
  screen.append(atlas);
  function showEdges(){
    axis.classList.toggle('earlier',axis.scrollLeft+axis.clientWidth<axis.scrollWidth-1);
    axis.classList.toggle('later',axis.scrollLeft>1);
  }
  axis.addEventListener('scroll',showEdges,{passive:true});

  // Cache projected rings and their bounds. During a pan only paint
  // polygons that intersect the map window.
  // The outlines are only needed on stage: fetch them after the first paint.
  let land,outlines=typeof talkLand!=='undefined';
  if(!outlines){
    const fetchLand=()=>{
      const script=document.createElement('script');
      script.src='js/land.js';
      script.onload=()=>{
        outlines=true;
        previous=-1;
        if(shown)drawTalks(...shown);
      };
      document.head.append(script);
    };
    if(document.readyState==='complete')fetchLand();
    else addEventListener('load',fetchLand,{once:true});
  }
  function projectLand(){
    return talkLand.map(ring=>{
      const path=new Path2D();
      let west=180,east=-180,north=Infinity,south=-Infinity;
      for(const [x,lat] of ring){
        const y=mercator(lat);
        path.lineTo(x,y);
        west=Math.min(west,x);east=Math.max(east,x);
        north=Math.min(north,y);south=Math.max(south,y);
      }
      path.closePath();
      const contains=cities.filter(city=>city.x>=west && city.x<=east &&
        city.y>=north && city.y<=south && c.isPointInPath(path,city.x,city.y));
      return {path,west,east,north,south,contains};
    });
  }
  function dot(x,y,r,fill){
    c.fillStyle=fill;
    c.beginPath();c.arc(x,y,r,0,tau);c.fill();
  }
  function paint(x,y,scale,focus,opacity,labelScale){
    if(outlines)land??=projectLand();
    c.setTransform(density,0,0,density,0,0);
    c.fillStyle='#dbeaf4';
    c.fillRect(0,0,640,480);
    c.save();
    c.translate(320,240);
    c.scale(scale,scale);
    c.translate(-x,-y);
    c.lineWidth=1.2/scale;
    c.lineJoin='round';
    c.strokeStyle='#8ba6bb';
    for(const shape of land||[]){
      if(shape.west>x+320/scale || shape.east<x-320/scale ||
         shape.north>y+240/scale || shape.south<y-240/scale)continue;
      c.fillStyle=shape.contains.includes(focus)?'#ffebd9':'#fffdf7';
      c.fill(shape.path);
      c.stroke(shape.path);
    }
    c.beginPath();
    for(let i=-180;i<=180;i+=5){
      c.moveTo(i,-120);c.lineTo(i,100);
      if(Math.abs(i)<80){
        const v=mercator(i);
        c.moveTo(-180,v);c.lineTo(180,v);
      }
    }
    c.lineWidth=.85/scale;
    c.strokeStyle='#41678325';
    c.stroke();
    c.restore();
    for(const city of cities){
      const u=320+(city.x-x)*scale,v=240+(city.y-y)*scale;
      dot(u,v,6,'#fff');
      dot(u,v,4,'#355a96');
    }
    const u=320+(focus.x-x)*scale,v=240+(focus.y-y)*scale;
    c.save();
    c.globalAlpha=opacity;
    c.translate(u,v-27);
    c.scale(labelScale,labelScale);
    c.translate(-u,27-v);
    dot(u,v,26,'#ed542832');
    dot(u,v,14,'white');
    dot(u,v,10,vermilion);
    c.font='600 29px "Segoe UI",sans-serif';
    c.textAlign='center';
    const width=Math.max(c.measureText(focus.name).width+44,170);
    c.fillStyle='#172c49';
    c.beginPath();
    if(c.roundRect)c.roundRect(u-width/2,v-124,width,87,7);
    else c.rect(u-width/2,v-124,width,87);
    c.moveTo(u-10,v-38);c.lineTo(u,v-27);c.lineTo(u+10,v-38);
    c.fill();
    c.fillStyle='white';
    c.fillText(focus.name,u,v-86);
    c.font='21px "Segoe UI",sans-serif';
    c.fillStyle='#e3edff';
    c.fillText(focus.country,u,v-57);
    c.restore();
  }

  let previous=-1,previousPhase,previousWidth,selected,shown;
  function drawTalks(item,y){
    shown=[item,y];
    if(!item.city){
      atlas.hidden=true;
      return;
    }
    atlas.hidden=false;
    const i=events.indexOf(item);
    const t=smoothRange(y,item.start,item.face);
    if(shownWidth===null){
      shownWidth=canvas.clientWidth;
      // A phone shows the map at a third of the size of the large screen.
      const k=shownWidth<400?Math.min(2,Math.max(1,Math.ceil(shownWidth*Math.min(devicePixelRatio,2)/160)/4)):2;
      if(k!==density){
        density=k;
        canvas.width=640*k;
        canvas.height=480*k;
      }
    }
    const width=shownWidth;
    if(i===previous && t===previousPhase && width===previousWidth)return;
    const index=i && t<.5?i-1:i;
    if(index!==selected || width!==previousWidth){
      const dot=points[index];
      // Pan only the timeline. Scrolling its ancestors would move the camera.
      axis.scrollLeft=dot.parentElement.offsetLeft+dot.offsetLeft+(dot.offsetWidth-axis.clientWidth)/2;
      showEdges();
      points[selected]?.removeAttribute('aria-current');
      dot.setAttribute('aria-current','location');
      selected=index;
    }
    previousWidth=width;
    previous=i;previousPhase=t;
    atlas.style.opacity=i===0?smoothRange(t,.44,1):1;
    const b=item.place,a=i?events[i-1].place:b;
    const focus=t<.5?a:b;
    canvas.setAttribute('aria-label',focus.name+', '+focus.country);
    const mix=(a,b)=>a+(b-a)*t;
    // Keep repeated venues stable. For the long jump to Xi’an, pull back
    // further so the user can see both regions during the crossing.
    const span=Math.hypot(a.x-b.x,a.y-b.y);
    const zoom=mix(a.scale,b.scale)/(1+Math.min(3,span*.04)*sin(PI*t)**2);
    paint(mix(a.x,b.x),mix(a.y,b.y),i?zoom:b.scale*(.68+.32*t),
      focus,a===b?1:smoothRange(Math.abs(t-.5),.04,.34),Math.min(2,Math.max(1,305/width)));
  }
  drawTalks.resized=()=>{shownWidth=null;previous=-1;};
  return drawTalks;
}
