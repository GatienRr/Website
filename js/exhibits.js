// Mount the original, linkable text on its physical support. Only the archive
// keeps its bindings. The motion controller decides when each item is read.
function mountExhibits(world,stage){
  function element(tag,className,text){
    const node=document.createElement(tag);
    node.className=className;
    if(text)node.textContent=text;
    return node;
  }
  function place(node,x,y,d,angle,scale=1){
    node.style.transform='translate3d('+x+'px,'+y+'px,'+(-d)+'px) rotateY('+angle+'deg) translateY(var(--lift,0px)) scale(var(--mount,'+scale+')) translate(-50%,-50%)';
    world.append(node);
  }
  const [about,data,health,historyScene,stageScene]=scenes;
  for(const s of scenes){
    s.id=chapterLinks[s.i].hash.slice(1);
    s.title=s.node.querySelector('h2').lastChild.textContent.trim();
    s.items=[...s.node.querySelectorAll('.volume')].map((node,local)=>({
      id:node.id,node,scene:s,local,short:node.querySelector('summary b').textContent
    }));
    if(s.i)sections[s.i].removeAttribute('id');
    s.node.remove();
  }
  function pane(item,className){
    const el=element('div',className);
    el.id=item.id;
    item.view=el;
    return el;
  }
  const caption=element('div','caption-rail');
  caption.id=about.id;
  stage.append(caption);
  for(const item of about.items){
    const panel=pane(item,'story');
    const title=element('h3','',item.short);
    panel.append(title,item.node.querySelector('p'));
    caption.append(panel);
  }

  const computer=element('div','display monitor');
  computer.id=data.id;
  place(computer,-1280,-185,3100,90,.8);
  const plots={
    'shelf-2-1':[descent,'Gradient descent','Optimization'],
    'shelf-2-2':[network,'Neural network','Machine learning'],
    'b2a-innovation':[signal,'Serum protein electrophoresis','Simulated signal'],
    'synthesante':[knowledgeMap,'Research topics','Knowledge map'],
    'installer-sante':[franceMap,'France','Illustrative locations']
  };
  const boards=[];
  for(const item of [...data.items,...health.items]){
    const s=item.scene;
    const screen=pane(item,'research');
    const [paint,label,detail]=plots[item.id];
    const figure=element('figure','chart');
    const canvas=element('canvas','');
    canvas.setAttribute('aria-hidden','true');
    const legend=element('figcaption','');
    legend.append(element('b','',label),element('span','',detail));
    figure.append(canvas,legend);
    const copy=element('div','research-copy');
    const heading=element('div','instrument-title');
    heading.append(element('b','',s.title),element('span','','0'+(item.local+1)+' / 0'+s.items.length));
    const text=element('div','scroll-copy');
    text.append(item.node.querySelector('article'));
    const img=item.node.querySelector('details img');
    if(img){
      // Show the picture over the tour. The link still opens it on its own
      // with a modified click.
      const link=element('a','aside-link','Data everywhere');
      link.href=img.getAttribute('src');
      const box=element('dialog','lightbox');
      box.setAttribute('aria-label',link.textContent);
      const close=element('button','lightbox-close','×');
      close.type='button';
      close.setAttribute('aria-label','Close');
      const picture=new Image();
      picture.src=link.href;
      picture.alt=img.alt;
      picture.width=img.width;
      picture.height=img.height;
      box.append(close,picture);
      document.body.append(box);
      link.addEventListener('click',event=>{
        if(event.ctrlKey||event.metaKey||event.shiftKey||event.altKey||!box.showModal)return;
        event.preventDefault();
        box.showModal();
      });
      // A click on the backdrop lands on the dialog itself.
      box.addEventListener('click',event=>{
        if(event.target!==picture)box.close();
      });
      addEventListener('scroll',()=>{if(box.open)box.close();},{passive:true});
      text.append(link);
    }
    copy.append(heading,text);
    screen.append(figure,copy);
    item.scroller=text;
    item.paint=(p,t)=>paint(prepare(canvas,440,292),p,t);
    if(s===data)computer.append(screen);
    else{
      const board=element('div','display placard');
      if(!item.local)board.id=health.id;
      board.append(screen);
      boards.push(board);
      item.distance=[5270,6790,8300][item.local];
      place(board,-1230,-139,item.distance,90,.76);
    }
    item.paint(.45,2);
  }

  historyScene.node.id=historyScene.id;
  historyScene.node.querySelector('.catalog-label').textContent='Scroll to open the books  ↓';
  historyScene.node.querySelector('small').textContent='Archives';
  place(historyScene.node,1440,-15,8820,-90);
  historyScene.items.forEach((book,n)=>book.n=n);

  const projection=element('div','display projection');
  place(projection,0,-80,11500,0);
  const content=stageScene.node.querySelector('.content');
  const topics=content.querySelector('.topics');
  const headings=[...content.querySelectorAll(':scope > h3')];
  const descriptions=[...content.querySelectorAll(':scope > p')];
  const photo=content.querySelector('figure');
  const works=stageScene.items;
  const starts=headings.map(heading=>works.findIndex(item=>
    heading.compareDocumentPosition(item.node) & Node.DOCUMENT_POSITION_FOLLOWING));
  const slides=[];
  const twoDigits=n=>String(n).padStart(2,'0');
  for(const [group,heading] of headings.entries()){
    const first=starts[group];
    const series=works.slice(first,starts[group+1]);
    const intro={id:group?heading.id:stageScene.id,scene:stageScene,local:first,group:group||null};
    const slide=pane(intro,'slide overview');
    const text=element('div','opening');
    intro.scroller=text;
    text.append(element('small','','05   /   '+twoDigits(group+1)),element('h2','',group?heading.textContent:stageScene.title),descriptions[group]);
    if(!group){
      text.append(topics);
      slide.append(text,stageScene.node.querySelector('.plot'));
    }else if(group===1){
      const canvas=element('canvas','');
      canvas.setAttribute('aria-hidden','true');
      const art=element('div','plot');
      art.append(canvas);
      slide.append(text,art);
      intro.paint=(p,t)=>signal(prepare(canvas,440,292),p,t);
    }else slide.append(text,photo);
    projection.append(slide);
    intro.paint?.(.4,2);
    slides.push(intro);
    for(const [index,item] of series.entries()){
      item.group=group;
      const el=pane(item,'slide reference series-'+group);
      const label=element('div','slide-label');
      if(!item.local)label.id=heading.id;
      const marker=element('span','',twoDigits(index+1)+'   /   '+twoDigits(series.length));
      label.append(element('b','',heading.textContent),marker);
      const body=element('div','slide-body');
      const article=item.node.querySelector('article');
      const copy=element('div','scroll-copy');
      copy.append(article);
      body.append(copy);
      el.append(label,body);
      if(group===2){
        const date=article.querySelector('time');
        item.city=article.dataset.city;
        item.year=date.dateTime.slice(0,4);
        const title=item.short.replace(' · '+item.city,'');
        item.short=item.city+' · '+date.textContent+' · '+title;
      }else{
        const illustration=item.node.querySelector('.publication-art');
        if(illustration)body.append(illustration);
        el.append(element('div','slide-credit','Gatien Ricotier    /    Strasbourg'));
      }
      item.scroller=copy;
      projection.append(el);
      slides.push(item);
    }
  }
  stageScene.items=slides;
  const drawTalks=mountTalkAtlas(projection,slides.filter(item=>item.city));
  // Clip moving slides on a child. Clipping a projected 3D plane itself can
  // make its links unreachable in Chromium.
  for(const display of world.querySelectorAll('.display')){
    const surface=element('div','display-surface');
    surface.append(...display.children);
    display.append(surface);
  }
  // Lay out compact displays in reading pixels. The mount scales the plane
  // into the room and the camera cancels that scale at the reading stop.
  function layout(width,height,focal){
    const fitted=width<1170 || height<610;
    const stacked=width<680 && height>width*.94;
    world.classList.toggle('fitted',fitted);
    world.classList.toggle('stacked',stacked);
    const room=parseFloat(getComputedStyle(root).getPropertyValue('--slide-space')) || 84;
    const margin=Math.round(Math.min(width,height)*.044);
    const w=Math.min(1040,width-2*margin);
    const h=Math.min(height-2*margin,Math.round(w*(stacked?2:.94)));
    function mount(nodes,span,rise,base,reserve=0){
      const available=Math.min(h,height-reserve-margin);
      const scale=Math.min(span/w,rise/available);
      const lift=base?(rise-available*scale)/2:0;
      for(const node of nodes){
        node.style.width=fitted?w+'px':'';
        node.style.height=fitted?available+'px':'';
        node.style.setProperty('--mount',fitted?scale:'');
        node.style.setProperty('--lift',fitted?lift+'px':'');
      }
      return {distance:focal*scale,dy:lift+reserve*scale/2};
    }
    const monitor=mount([computer],1008,568,true);
    const lab=mount(boards,950,547,true);
    const shelf=mount([historyScene.node],1200,700,false);
    const screen=mount([projection],1780,910,false,room);
    // The bibliography is static while the slides are projected.
    illustrate(4,chart,.4,2,0);
    return fitted?{monitor,lab,shelf,screen}:null;
  }
  return {computer,projection,drawTalks,layout};
}

