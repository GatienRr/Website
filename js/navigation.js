// The labels determine the exact nodes, including when the window changes size.
const tourNavigation=(()=>{
  const svg=menu.querySelector('.route');
  const traces=svg.querySelector('#trajectories');
  const distance=svg.querySelector('#distance rect');
  const traveller=svg.querySelector('.traveller');
  const folder=document.querySelector('.publication-menu');
  const browse=document.querySelector('#browse');
  const list=document.querySelector('#publication-links');
  const links=[...list.querySelectorAll('a')];
  let centers=[],section=0,progress=0;
  function locate(i,p,redraw){
    if(!redraw && i===section && p===progress)return;
    const moved=redraw || i!==section;
    section=i;
    progress=p;
    const x=centers[i]+p*((centers[i+1]??centers[i])-centers[i]);
    distance.setAttribute('width',x);
    traveller.setAttribute('cx',x);
    if(moved)chapterLinks.forEach((link,index)=>{
      link.classList.toggle('passed',index<i);
      if(index===i)link.setAttribute('aria-current','location');
      else link.removeAttribute('aria-current');
    });
  }
  function draw(){
    const left=menu.getBoundingClientRect().left;
    centers=chapterLinks.map(link=>{
      const r=link.getBoundingClientRect();
      return r.left-left+r.width/2;
    });
    svg.setAttribute('viewBox','0 0 '+menu.clientWidth+' 44');
    traces.replaceChildren();
    // A fan of damped oscillations meets at each stop.
    for(const k of [-1,-.55,0,.55,1]){
      const path=document.createElementNS(svg.namespaceURI,'path');
      let d='M'+centers[0]+' 22';
      for(let j=1;j<centers.length;j++){
        const a=centers[j-1],b=centers[j],dx=(b-a)*.32;
        const y=22+k*(j%2?1:-1)*[0,19,14,9,5][j];
        d+=' C'+(a+dx)+' '+y+' '+(b-dx)+' '+y+' '+b+' 22';
      }
      path.setAttribute('d',d);
      if(!k)path.classList.add('axis');
      traces.append(path);
    }
    locate(section,progress,true);
  }
  new ResizeObserver(draw).observe(menu);
  draw();

  let hoverTimer;
  function disclose(open){
    clearTimeout(hoverTimer);
    browse.setAttribute('aria-expanded',String(open));
    list.hidden=!open;
  }
  browse.addEventListener('click',()=>disclose(list.hidden));
  // Hover the title to preview the topics. The title still leads directly
  // to the auditorium, and the separate chevron toggles the list.
  chapterLinks.at(-1).addEventListener('pointerenter',e=>{
    if(e.pointerType==='mouse')hoverTimer=setTimeout(()=>disclose(true),180);
  });
  folder.addEventListener('pointerenter',()=>clearTimeout(hoverTimer));
  folder.addEventListener('pointerleave',()=>{
    clearTimeout(hoverTimer);
    if(!folder.contains(document.activeElement))hoverTimer=setTimeout(()=>disclose(false),220);
  });
  document.addEventListener('click',e=>{
    if(!browse.contains(e.target))disclose(false);
  });
  document.addEventListener('focusin',e=>{
    if(!folder.contains(e.target))disclose(false);
  });
  document.addEventListener('keydown',e=>{
    if(e.key==='Escape' && !list.hidden){
      e.preventDefault();
      disclose(false);
      browse.focus({preventScroll:true});
    }
    if(!folder.contains(e.target) || !['ArrowUp','ArrowDown'].includes(e.key))return;
    e.preventDefault();
    disclose(true);
    const index=links.indexOf(document.activeElement);
    const next=e.key==='ArrowDown'?index+1:index<1?links.length-1:index-1;
    links[next%links.length].focus({preventScroll:true});
  });
  addEventListener('wheel',()=>disclose(false),{passive:true});

  // Keep the native, reduced-motion layout navigable without the camera.
  function nativeFlow(){
    const points=[...document.querySelectorAll('#expose .content > h3')];
    const update=()=>{
      const limit=innerHeight*.32;
      const i=Math.max(0,sections.findLastIndex(s=>s.getBoundingClientRect().top<=limit));
      locate(i,0);
      selectTopic(i===4?points.findLastIndex(h=>h.getBoundingClientRect().top<=limit)+1:-1);
    };
    addEventListener('scroll',update,{passive:true});
    update();
  }
  function selectTopic(n){
    links.forEach((link,i)=>{
      if(i===n)link.setAttribute('aria-current','location');
      else link.removeAttribute('aria-current');
    });
  }

  function projectionBar(slides){
    const bar=document.createElement('nav');
    bar.setAttribute('aria-label','Publications and talks');
    bar.className='slide-nav';
    bar.hidden=true;
    document.body.append(bar);
    function control(label,icon){
      const a=document.createElement('a');
      a.className='screen-control';
      a.setAttribute('aria-label',label);
      const svg=document.createElementNS('http://www.w3.org/2000/svg','svg');
      svg.setAttribute('viewBox','0 0 24 24');
      svg.setAttribute('aria-hidden','true');
      const path=document.createElementNS(svg.namespaceURI,'path');
      path.setAttribute('d',icon);
      svg.append(path);
      a.append(svg);
      return a;
    }
    const prev=control('Previous slide','M21 12H3m8-8-8 8 8 8');
    const next=control('Next slide','M3 12h18m-8-8 8 8-8 8');
    bar.append(prev);
    const groups=links.slice(1).map((link,i)=>{
      const group=document.createElement('div');
      group.className='slide-group series-'+i;
      const heading=document.createElement('a');
      heading.href=link.hash;
      heading.textContent=['History of mathematics','Medical biology & data science','Talks'][i];
      const strip=document.createElement('div');
      strip.className='strip';
      group.append(heading,strip);
      bar.append(group);
      return {group,strip,heading};
    });
    bar.append(next);
    for(const slide of slides){
      if(!slide.node)continue;
      const mark=document.createElement('a');
      mark.href='#'+slide.id;
      mark.setAttribute('aria-label',slide.short);
      const tip=document.createElement('span');
      tip.textContent=slide.short;
      mark.append(tip);
      groups[slide.group].strip.append(mark);
      slide.mark=mark;
    }
    function point(link,item){
      if(item){
        link.href='#'+item.id;
        link.removeAttribute('aria-disabled');
      }else{
        link.removeAttribute('href');
        link.setAttribute('aria-disabled','true');
      }
    }
    let previous;
    return function update(slide){
      if(previous===slide)return;
      previous=slide;
      bar.hidden=!slide;
      selectTopic(slide?(slide.group??-1)+1:-1);
      if(!slide)return;
      const index=slides.indexOf(slide);
      point(prev,slides[index-1]);
      point(next,slides[index+1]);
      bar.querySelector('[aria-current]')?.removeAttribute('aria-current');
      groups.forEach(({group},i)=>group.classList.toggle('current',i===slide.group));
      const active=slide.mark||groups[slide.group]?.heading;
      active?.setAttribute('aria-current','location');
    };
  }
  return {locate,nativeFlow,projectionBar};
})();
