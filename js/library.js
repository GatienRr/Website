function smoothRange(n,start,end){
  const u=clamp((n-start)/(end-start));
  return u*u*(3-2*u);
}

// Interpolate the intermediate camera poses without coming to a stop at each
// one. The ends have zero velocity so that a reading pause is perfectly still.
function travel(path,t){
  const u=clamp(t)*(path.length-1);
  const i=Math.min(Math.floor(u),path.length-2);
  const a=path[i],b=path[i+1],f=u-i;
  return a.map((v,k)=>{
    const start=i?(b[k]-path[i-1][k])/2:0;
    const end=path[i+2]?(path[i+2][k]-v)/2:0;
    return v+(b[k]-v)*f*f*(3-2*f)+f*(1-f)*((1-f)*start-f*end);
  });
}

(() => {
  reduced.addEventListener('change',()=>location.reload());
  if(reduced.matches || !CSS.supports('transform-style','preserve-3d')){
    document.querySelectorAll('.volume').forEach(el=>el.open=true);
    tourNavigation.nativeFlow();
    // On rotation, keep a direct link aligned below the header if the
    // reader has not scrolled away from it. Leave free reading to the browser.
    let aligned,previousWidth=innerWidth;
    addEventListener('scroll',()=>{
      if(previousWidth!==innerWidth)return;
      const link=document.getElementById(location.hash.slice(1));
      const top=parseFloat(getComputedStyle(root).scrollPaddingTop);
      aligned=link && Math.abs(link.getBoundingClientRect().top-top-
        parseFloat(getComputedStyle(link).scrollMarginTop))<2?link:null;
    },{passive:true});
    addEventListener('resize',()=>{
      for(const scene of scenes)illustrate(scene.i,scene.canvas,.4,2,0);
      if(previousWidth!==innerWidth)aligned?.scrollIntoView();
      previousWidth=innerWidth;
    });
    // The full document is taller than the tour. Keep the requested topic
    // in view when changing the system preference from the middle of a visit.
    const target=document.getElementById(location.hash.slice(1));
    if(target)addEventListener('pageshow',()=>{
      requestAnimationFrame(()=>target.scrollIntoView());
    },{once:true});
    return;
  }
  const stage=document.querySelector('#aisle');
  const world=document.querySelector('#world');
  const hero=document.querySelector('.hero');
  const skyline=hero.querySelector('.skyline');
  const jacket=hero.querySelector('.frontispiece');
  const exit=document.querySelector('footer');
  // One native snap position per reading stop: a gesture always ends on a
  // stop and never passes one, with a wheel, a trackpad, a key or a finger.
  const rail=document.createElement('div');
  rail.className='snap-rail';
  rail.setAttribute('aria-hidden','true');
  document.body.append(rail);
  drawStrasbourg(skyline);
  const drawAisle=libraryBackdrop(stage);
  root.classList.add('tour');
  root.classList.remove('booting');
  const {computer,projection,drawTalks,layout}=mountExhibits(world,stage);
  const [about,data,health,archiveScene,talks]=scenes;
  const showProjectionNav=tourNavigation.projectionBar(talks.items);
  const books=archiveScene.items;
  const shelfStop={id:archiveScene.id,scene:archiveScene};
  const reader=createReader(books);

  let width,height,focal,unit,total,finish,threshold,cityHeight,spire;
  let active,lastTime=0,lastPosition=-1,lastFrame=0,lastStep=0;
  let stops=[],destinations=new Map(),marks=[];
  let settleTimer;
  // Nothing recentres the page while a finger is down, and the room only
  // adapts to a folding address bar once the gesture is over.
  const coarse=matchMedia('(pointer:coarse)').matches;
  let touching=false,pendingResize=false,viewWidth,viewHeight;
  const setInert=(node,value)=>{if(node.inert!==value)node.inert=value;};
  function measure(){
    // Hold the stage at the measured height. A phone's address bar can then
    // fold away during a swipe without resizing the room under the finger.
    root.style.removeProperty('--stage');
    width=stage.clientWidth;
    height=stage.clientHeight;
    root.style.setProperty('--stage',height+'px');
    viewWidth=innerWidth;
    viewHeight=innerHeight;
    focal=Math.min(width*.65,height*1.07);
    stage.style.setProperty('--focus',focal+'px');
    hero.hidden=false;
    const below=jacket.offsetWidth===width;
    cityHeight=below?Math.max(1,height-jacket.offsetHeight):height;
    spire=below?width*.53:(width+jacket.offsetWidth)/2;
    const planes=layout(width,height,focal);
    reader.size(width,height);
    destinations=new Map([['page-top',0],['apropos',0]]);
    stops=[];
    // A swipe is shorter than a turn of the wheel: shorten the track on touch.
    unit=coarse?Math.max(500,Math.min(700,height*.8)):Math.max(625,Math.min(940,height));
    let y=0;
    const snaps=[0];
    // Long text is read in steps of less than half a screen.
    function chapters(face,extra){
      const n=Math.ceil(extra/(height*.42));
      for(let k=1;k<=n;k++)snaps.push(face+.14*unit+extra*k/n);
    }
    // Camera coordinates: lateral, vertical (down), distance, yaw, pitch.
    let pose=[-170,-680,-1980,0,31];
    function stop(item,move,pause,...path){
      const start=y;
      const face=y+move*unit;
      const extra=item.scroller?Math.max(0,item.scroller.scrollHeight-item.scroller.clientHeight):0;
      // The snap holds the reader in place, so the still stretch after each
      // stop stays short: the next move starts as soon as the page does.
      const hold=Math.max(extra?.2:.12,pause*.45);
      const end=face+hold*unit+extra;
      Object.assign(item,{start,face,end,extra,path:[pose,...path],shownTop:-1});
      pose=path.at(-1);
      stops.push(item);
      destinations.set(item.id,face+Math.min(42,hold*unit*.25));
      snaps.push(destinations.get(item.id));
      chapters(face,extra);
      y=end;
    }
    const fit=(w,h,span=.85)=>focal*Math.max(w/(width*span),h/(height*.8));
    const workstation=[(planes?.monitor.distance??fit(1008,568))-1280,-185+(planes?.monitor.dy??0),3100,-90,0];
    const labX=(planes?.lab.distance??fit(950,547,.78))-1230;
    const labY=-139+(planes?.lab.dy??0);
    const shelf=[1440-(planes?.shelf.distance??fit(1200,700)),-15,8820,90,0];
    const auditorium=[-155,-35,11500-focal*Math.max(2670/width,1510/height),0,0];
    const screen=planes?[0,-80+planes.screen.dy,11500-planes.screen.distance,0,0]:
      [0,-22,11500-focal*Math.max(1780/(width*.8),910/(height*.77)),0,0];
    stop(about.items[0],1.53,.4,[-165,-655,-1530,0,25],[-145,-390,-820,0,13],[-110,-115,-270,0,3]);
    threshold=about.items[0].face;
    stop(about.items[1],.72,.38,[-325,-140,340,-67,4]);
    stop(about.items[2],1.08,.38,[-40,-185,710,0,5],[245,-115,960,65,4]);
    stop(about.items[3],.78,.42,[-100,-85,1440,0,2]);
    stop(data.items[0],1.52,.72,[-105,-190,2350,-32,7],[80,-200,3010,-78,2],workstation);
    stop(data.items[1],.38,.72,workstation);
    for(const [i,item] of health.items.entries()){
      const d=item.distance;
      stop(item,i ? .83 : 1.04,.62,[labX+350,-195,d-(i?740:1090),-72,6],[labX,labY,d,-90,0]);
    }
    stop(shelfStop,2.1,.38,
      [0,-172,8490,-56,6],[-80,-220,8680,0,7],[-110,-110,8800,62,4],shelf);
    for(const book of books){
      book.start=y;
      book.face=y+unit*.95;
      book.end=book.face+unit*.25+(book.extra||0);
      book.closed=book.end+unit*.64;
      book.path=[shelf,shelf];
      stops.push(book);
      destinations.set(book.id,book.face+42);
      snaps.push(book.face+42);
      chapters(book.face,book.extra||0);
      // Leave the volume on the shelf for a moment before taking the next.
      y=book.closed+unit*.18;
    }
    for(const [i,item] of talks.items.entries()){
      // Establish the stage, then finish the approach on the title slide.
      if(!i)stop(item,2.1,1.25,[180,-160,8970,38,5],[-95,-148,9310,0,3],auditorium,screen);
      else if(item.view.classList.contains('overview'))stop(item,.32,.82,screen);
      else if(item.group===2)stop(item,.42,.46,screen);
      else stop(item,.28,.42,screen);
    }
    destinations.set('history-publications',destinations.get(talks.items[1].id));
    for(const s of scenes){
      const first=stops.find(item=>item.scene===s);
      s.enter=first.start;
      s.face=first.face;
      destinations.set(s.id,destinations.get(first.id));
    }
    finish=y;
    total=Math.ceil(finish+unit*.68);
    root.style.setProperty('--track',(innerHeight+total)+'px');
    snaps.push(total);
    marks=snaps;
    rail.replaceChildren(...snaps.map(top=>{
      const mark=document.createElement('i');
      mark.style.top=top+'px';
      return mark;
    }));
    drawTalks.resized();
    for(const panel of about.items)panel.shown=null;
    lastPosition=-1;
  }
  function entry(y){
    const t=y/threshold;
    hero.hidden=t>=.63;
    if(hero.hidden)return;
    const zoom=smoothRange(t,0,.32);
    const plunge=smoothRange(t,.22,.64);
    // Keep the portrait still. The city expands across the opening spread,
    // brings the finial to centre, then follows the sandstone down to the hall.
    const trim=smoothRange(t,.025,.27);
    const visible=cityHeight+(height-cityHeight)*trim;
    const scale=Math.max(visible/1500,width/(cityHeight<height?1880:4300))*(1+1.5*zoom+1.4*plunge);
    const x=spire+(width*.5-spire)*zoom;
    const top=height-visible+visible*(.123333+.18*zoom)-(185+895*plunge)*scale;
    hero.style.setProperty('--titles',1-smoothRange(t,0,.115));
    skyline.style.transform='translate3d('+(x-1000*scale)+'px,'+top+'px,0) scale('+scale+')';
    hero.style.setProperty('--trim',(100*trim)+'%');
    const edge=100-128*smoothRange(t,.4,.63);
    hero.style.maskImage=edge===100?'none':'linear-gradient(black '+edge+'%, transparent '+(edge+28)+'%)';
    setInert(hero,t>.04);
  }
  function camera(y,item){
    const view=travel(item.path,(y-item.start)/(item.face-item.start));
    const [x,v,d,yaw,pitch]=view;
    entry(y);
    if(y>=threshold*.39)drawAisle(width,height,focal,view);
    world.style.transform='translateZ('+focal+'px) rotateX('+(-pitch)+'deg) rotateY('+yaw+
      'deg) translate3d('+(-x)+'px,'+(-v)+'px,'+d+'px)';
    const end=smoothRange(y,finish,total-1);
    if(end===shownEnd)return;
    shownEnd=end;
    exit.style.transform='translateY('+((1-end)*112)+'%)';
    setInert(exit,end<.65);
    exit.style.visibility=end===0?'hidden':'visible';
  }
  let shownEnd=-1;

  function show(item,amount,offset,live){
    const el=item.view;
    const key=amount+'/'+offset+'/'+live;
    if(item.shown===key)return;
    item.shown=key;
    el.style.visibility=amount>0?'visible':'hidden';
    el.style.opacity=amount;
    el.style.transform='translateY('+offset+'px)';
    el.inert=!live;
  }
  function changeSlide(scene,y,live){
    const items=scene.items;
    const index=Math.max(0,items.findLastIndex(i=>i.start<=y));
    const current=items[index];
    const f=index?smoothRange(y,current.start,current.face):1;
    for(const [i,item] of items.entries()){
      const offset=i-index+1-f;
      if(Math.abs(offset)>=1){
        show(item,0,0,false);
        continue;
      }
      if(scene===talks && !current.city){
        // Move one soft edge across the projection instead of fading the
        // entire screen to white. The map has its own transition for talks.
        const feather=10;
        const edge=100-(100+2*feather)*Math.abs(offset);
        const direction=offset>0?'top':'bottom';
        item.view.style.maskImage=offset===0?'none':
          `linear-gradient(to ${direction},black ${edge}%,transparent ${edge+feather}%)`;
        show(item,1,40*offset,live && Math.abs(offset)<.2);
      }else{
        const opacity=1-smoothRange(Math.abs(offset),0,.56);
        item.view.style.maskImage='none';
        show(item,opacity,85*offset,live && opacity>.8);
      }
    }
  }
  function render(y){
    const item=stops.find(i=>y<(i.closed??i.end))||stops.at(-1);
    // In a gap the arrows already target the next stop, but the shelf
    // remains visible and clickable until the camera actually leaves it.
    const s=y<item.start?archiveScene:item.scene;
    active=item;
    camera(y,item);
    const next=scenes[s.i+1];
    tourNavigation.locate(s.i,next?clamp((y-s.enter)/(next.enter-s.enter)):0);
    showProjectionNav(y>=talks.face-12 && y<=finish?item:null);
    const progress=clamp((y-item.face)/(item.end-item.face));
    const reading=clamp((y-item.face-.14*unit)/Math.max(1,item.extra||0));
    // Reading scrollTop back would force a layout of the room on every frame.
    const top=Math.round(item.extra*reading);
    if(item.scroller && item.shownTop!==top){
      item.shownTop=top;
      item.scroller.scrollTop=top;
      item.scroller.classList.toggle('overflow',top<item.extra-1);
      item.scroller.classList.toggle('continued',top>1);
    }
    for(const panel of about.items){
      const incoming=smoothRange(y,panel.face-.23*unit,panel.face);
      const outgoing=smoothRange(y,panel.end,panel.end+.18*unit);
      const opacity=incoming-outgoing;
      show(panel,opacity,28*(1-incoming-outgoing),opacity>.8);
    }
    changeSlide(data,y,s===data);
    changeSlide(talks,y,s===talks);
    drawTalks(item,y);
    for(const entry of health.items)setInert(entry.view,entry!==item);
    setInert(computer,s!==data);
    setInert(projection,s!==talks || y<talks.face-50 || y>finish);
    archiveScene.progress=clamp((y-archiveScene.face)/(talks.enter-archiveScene.face));
    const phase=s===archiveScene && item.closed?
      Math.min(clamp((y-item.start)/(item.face-item.start)),clamp((item.closed-y)/(item.closed-item.end))):0;
    setInert(archiveScene.node,s!==archiveScene || y<s.face-12 || phase>.2);
    if(phase>0)reader.draw(item,phase,reading);
    else reader.hide();
    item.progress=progress;
  }

  // The page snaps from stop to stop faster than a camera should travel.
  // The camera follows it with an eased start, a top speed and a soft
  // landing, so the plunge and the long turns keep their pace.
  function tick(now){
    const target=Math.min(total,Math.max(0,scrollY));
    const delta=target-lastPosition;
    const elapsed=Math.min(48,now-lastFrame);
    lastFrame=now;
    let y=target;
    if(lastPosition>=0 && Math.abs(delta)>=.6 && Math.abs(delta)<=unit*3.2){
      let step=delta*(1-Math.exp(-elapsed/(touching?36:150)));
      if(!touching){
        // Under a finger the room tracks the drag. Otherwise limit the speed.
        // Take the plunge from the spire and the books at a slower pace.
        const pace=lastPosition<threshold?.0008:
          lastPosition>=books[0].start && lastPosition<books.at(-1).closed?.0006:.0017;
        const limit=Math.min(unit*pace*elapsed,Math.abs(lastStep)+unit*.0003*elapsed);
        step=Math.max(-limit,Math.min(limit,step));
      }
      y=lastPosition+step;
      lastStep=step;
    }else lastStep=0;
    if(lastPosition!==y){render(y);lastPosition=y;}
    if(now-lastTime>32 && !document.hidden){
      lastTime=now;
      const t=now/1000;
      active.paint?.(active.progress,t);
      if(lastPosition>=archiveScene.enter && lastPosition<talks.enter)
        illustrate(3,archiveScene.canvas,archiveScene.progress,t,0);
    }
    requestAnimationFrame(tick);
  }
  function navigate(id,remember=true){
    if(!destinations.has(id))return;
    if(remember && location.hash!=='#'+id)history.pushState(null,'','#'+id);
    const top=destinations.get(id);
    // Travel to a neighbouring stop, including a single volume change
    // wherever reading stopped. Cut straight to a distant one.
    const adjacentBook=active.closed && books.some(book=>book.id===id && Math.abs(book.n-active.n)===1);
    if(!adjacentBook && Math.abs(top-scrollY)>=unit*3.2)lastPosition=-1;
    scrollTo({top,behavior:'instant'});
  }
  document.addEventListener('click',event=>{
    if(event.ctrlKey||event.metaKey||event.altKey||event.shiftKey)return;
    const link=event.target.closest('a[href^="#"]');
    const book=event.target.closest('.volume>summary');
    const id=link?.hash.slice(1)||book?.parentElement.id;
    if(!destinations.has(id))return;
    event.preventDefault();
    navigate(id);
  });
  const flip=step=>{
    const goal=stops[stops.indexOf(active)+step];
    if(goal)navigate(goal.id);
    else if(step<0)navigate('page-top');
  };
  document.querySelector('#prev').onclick=()=>flip(-1);
  document.querySelector('#next').onclick=()=>flip(1);
  document.querySelector('#return').onclick=()=>navigate(archiveScene.id);
  // Tab can scroll an overflow:hidden article independently of the tour.
  // Keep the focused link in the same place on the next scroll or rotation.
  document.addEventListener('focusin',event=>{
    const {extra,face,scroller,closed}=active;
    if(!extra || !event.target.matches(':focus-visible'))return;
    const start=face+.14*unit;
    const offset=Math.min(extra,Math.max(0,scrollY-start));
    let target;
    if(scroller?.contains(event.target)){
      target=scroller.scrollTop;
    }else if(closed && event.target.closest('#reader')){
      const bounds=event.target.getBoundingClientRect();
      const top=stage.getBoundingClientRect().top+8;
      target=offset+Math.min(0,bounds.top-top)+Math.max(0,bounds.bottom-innerHeight+8);
    }
    if(target===undefined || Math.abs(target-offset)<1)return;
    lastPosition=-1;
    scrollTo({top:start+Math.min(extra,Math.max(0,target)),behavior:'instant'});
  });
  document.addEventListener('keydown',e=>{
    if(e.defaultPrevented||e.ctrlKey||e.altKey||e.metaKey||document.querySelector('dialog[open]'))return;
    if(e.key==='Escape' && !document.querySelector('#reader').hidden)navigate(archiveScene.id);
    if(e.key==='ArrowRight'||e.key==='ArrowLeft'){
      e.preventDefault();
      if(scrollY<active.face-1 && e.key==='ArrowRight')navigate(active.id);
      else flip(e.key==='ArrowRight'?1:-1);
    }
  });
  addEventListener('popstate',()=>navigate(location.hash.slice(1)||'page-top',false));
  // Once the page is at rest, record the stop in the address.
  let previousY=scrollY;
  addEventListener('scroll',()=>{
    previousY=scrollY;
    rest();
  },{passive:true});
  function rest(){
    clearTimeout(settleTimer);
    settleTimer=setTimeout(settle,160);
  }
  function settle(){
    if(touching)return;
    if(swipe){
      const {i,direction}=swipe;
      swipe=null;
      if(direction && nearest()===i)return advance(i,direction);
    }
    if(pendingResize){
      pendingResize=false;
      if(innerWidth!==viewWidth || innerHeight!==viewHeight)resize();
    }
    const b=stops.find(i=>scrollY<(i.closed??i.end));
    if(!b)return;
    const id=scrollY<b.start?archiveScene.id:b.id;
    if(scrollY===0){
      if(location.hash)history.replaceState(null,'',location.href.split('#')[0]);
    }else if(scrollY>=b.face-1 && location.hash!=='#'+id)history.replaceState(null,'','#'+id);
  }
  // The browser decides where a native scroll comes to rest, and a short
  // turn of the wheel or a slow swipe can fall back to where it started.
  // Make every such gesture advance by exactly one stop.
  const nearest=()=>marks.reduce((best,top,i)=>Math.abs(top-scrollY)<Math.abs(marks[best]-scrollY)?i:best,0);
  function advance(from,direction){
    const top=marks[from+direction];
    if(top!==undefined)scrollTo({top,behavior:'instant'});
  }
  let wheelStep=0,wheelLast=0,wheelSize=0;
  addEventListener('wheel',event=>{
    if(event.ctrlKey || document.querySelector('dialog[open]') || event.target.closest?.('#publication-links'))return;
    if(Math.abs(event.deltaX)>Math.abs(event.deltaY))return;
    event.preventDefault();
    const now=event.timeStamp,size=Math.abs(event.deltaY);
    if(size<1)return;
    // A trackpad keeps sending a fading tail after the fingers lift. Count
    // a new gesture after a pause, or when a steady input is held.
    const fresh=now-wheelLast>140 || (now-wheelStep>520 && size>=wheelSize && size>=20);
    wheelLast=now;
    wheelSize=size;
    if(!fresh || now-wheelStep<280)return;
    wheelStep=now;
    const i=nearest(),ahead=event.deltaY>0?1:-1;
    // Between two stops, finish the move in the direction of the gesture.
    if(Math.abs(marks[i]-scrollY)>2 && (marks[i]-scrollY)*ahead>0)advance(i,0);
    else advance(i,ahead);
  },{passive:false});
  let swipe=null;
  addEventListener('touchstart',event=>{
    touching=true;
    const i=nearest();
    swipe=event.touches.length===1 && Math.abs(marks[i]-scrollY)<3 && !document.querySelector('dialog[open]')?
      {i,y:event.touches[0].clientY,x:event.touches[0].clientX,direction:0}:null;
  },{passive:true});
  for(const type of ['touchend','touchcancel'])addEventListener(type,event=>{
    touching=event.touches.length>0;
    if(touching)return;
    const touch=event.changedTouches[0];
    if(swipe && touch && type==='touchend'){
      const dy=swipe.y-touch.clientY;
      swipe.direction=Math.abs(dy)>24 && Math.abs(dy)>Math.abs(swipe.x-touch.clientX)?Math.sign(dy):0;
    }else swipe=null;
    rest();
  },{passive:true});
  // Wrapping changes the length of a reading stop. Preserve the phase
  // (approach, reading, closing, gap or footer) independently of that length.
  function phases(item){
    if(!item)return [finish,total];
    const read=item.face+unit*.14;
    return [item.start-unit*.18,item.start,item.face,read,read+item.extra,item.end,item.closed??item.end];
  }
  function resize(){
    const y=previousY;
    const item=stops.find(stop=>y<(stop.closed??stop.end));
    const before=phases(item);
    const i=Math.min(before.length-2,before.findLastIndex(position=>position<=y));
    const fraction=clamp((y-before[i])/Math.max(1,before[i+1]-before[i]));
    clearTimeout(settleTimer);
    measure();
    const after=phases(item);
    scrollTo({top:after[i]+fraction*(after[i+1]-after[i]),behavior:'instant'});
    previousY=scrollY;
  }
  addEventListener('resize',()=>{
    // The address bar only changes the height, by a small amount. Any other
    // change (rotation, window, split screen) is laid out immediately.
    const barOnly=coarse && innerWidth===viewWidth && Math.abs(innerHeight-viewHeight)<viewHeight*.22;
    if(!barOnly)return resize();
    pendingResize=true;
    rest();
  });
  history.scrollRestoration='manual';
  measure();
  scrollTo({top:destinations.get(location.hash.slice(1))||0,behavior:'instant'});
  tick(performance.now());
})();

// Safari before 16 has no container units: hand each container its own size.
if(!CSS.supports('width','1cqw')){
  const sized=new ResizeObserver(entries=>{
    for(const {target,contentRect} of entries){
      target.style.setProperty('--cw',contentRect.width/100+'px');
      target.style.setProperty('--ch',contentRect.height/100+'px');
    }
  });
  for(const node of document.querySelectorAll('.jacket,.display,#world .chapter'))sized.observe(node);
}
