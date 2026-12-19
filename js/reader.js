// The same physical book travels from the real spine position into the spread.
// All transforms are functions of scroll progress and run equally in reverse.
function createReader(books) {
  const box=document.querySelector('#reader');
  const rig=box.querySelector('.rig');
  const hinge=box.querySelector('.hinge');
  const board=box.querySelector('.cover-art');
  const left=box.querySelector('.title-page .printed');
  const right=box.querySelector('.pages .printed');
  const spine=box.querySelector('.spine');
  const controls=box.querySelector('.reader-tools');
  let current=null, w, h, thick, origin, stacked, shelfX, shelfY;
  for(const book of books){
    const print=new Image();
    print.alt='';
    print.src=book.node.dataset.cover;
    book.print=print;
  }

  // The archival essays have a paragraph break at the turn of the page.
  // Reuse the actual markup, including inline links and the optional subtitle.
  function setText(book) {
    const article=book.node.querySelector('.leaf article').cloneNode(true);
    const heading=article.querySelector('h3');
    const title=document.createElement('h2');
    title.id='book-title';
    title.textContent=heading?.textContent || book.short;
    heading?.remove();
    const opening=article.querySelector('p');
    left.replaceChildren(title);
    while(article.firstElementChild && article.firstElementChild!==opening){
      left.append(article.firstElementChild);
    }
    left.append(opening);
    right.replaceChildren(...article.children);
    const manuscript=book.node.querySelector('.leaf figure img');
    if(manuscript){
      const link=document.createElement('a');
      link.className='manuscript';
      link.textContent='View manuscript ↗';
      link.title=manuscript.alt;
      link.href=manuscript.getAttribute('src');
      link.target='_blank';
      link.rel='noopener';
      right.append(link);
    }
    left.parentElement.dataset.volume='Vol. '+String(book.n+1).padStart(2,'0');
  }
  function dimensions(width,height){
    w=width;
    h=height;
    thick=Math.round(h*.1);
    box.style.setProperty('--w',w+'px');
    box.style.setProperty('--h',h+'px');
    box.style.setProperty('--d',thick+'px');
  }
  function fits(){
    return left.scrollHeight<=left.clientHeight && right.scrollHeight<=right.clientHeight &&
      controls.scrollWidth<=controls.clientWidth;
  }
  function smallest(low,high,accept){
    while(low<high){
      const mid=Math.floor((low+high)/2);
      if(accept(mid))high=mid;
      else low=mid+1;
    }
    return low;
  }
  function size(width,height){
    // On a phone the two pages meet along a horizontal binding.
    // Measure the actual print with the new margins before sizing the rig.
    stacked=height>width || width<560;
    box.classList.toggle('stacked',stacked);
    const inset=Math.max(10,Math.round(Math.min(width,height)*.025));
    const maxW=Math.floor((width-2*inset)/(stacked?1:2));
    const available=height-2*inset-12;
    const maxH=Math.floor(available/(stacked?2:1));
    box.classList.toggle('compact',maxW<460 || maxH<400);
    box.hidden=false;
    // Set one reading size for the whole collection. Only the most
    // demanding spread should need the full available area.
    dimensions(maxW,maxH);
    const minimum=15;
    let typeSize=Math.max(minimum,Math.ceil(Math.min(maxW*.05,maxH*.06)));
    for(const book of books){
      setText(book);
      box.style.setProperty('--reading-size',typeSize+'px');
      if(fits() || typeSize===minimum)continue;
      typeSize-=smallest(1,typeSize-minimum,reduction=>{
        box.style.setProperty('--reading-size',(typeSize-reduction)+'px');
        return fits();
      });
    }
    box.style.setProperty('--reading-size',typeSize+'px');
    // Scale each book down until the longer of its two pages just fits,
    // then trim excess height left by the last line break.
    for(const book of books){
      setText(book);
      dimensions(maxW,maxH);
      if(!fits()){
        // A short viewport can pan across the open spread during the
        // reading stop. The closed cover still fits in the frame.
        book.width=maxW;
        book.height=smallest(maxH,maxH+left.scrollHeight+right.scrollHeight,candidate=>{
          dimensions(maxW,candidate);
          return fits();
        })+4;
        book.extra=book.height*(stacked?2:1)-available;
        book.coverScale=Math.min(1,available/book.height);
        continue;
      }
      book.extra=0;
      book.coverScale=1;
      const pageHeight=width=>Math.ceil(maxH*width/maxW);
      const pageWidth=smallest(Math.ceil(maxW*.62),maxW,candidate=>{
        dimensions(candidate,pageHeight(candidate));
        return fits();
      });
      book.width=Math.min(maxW,pageWidth+Math.ceil(typeSize*.4));
      const limit=pageHeight(book.width);
      const needed=smallest(Math.floor(limit*.8),limit,candidate=>{
        dimensions(book.width,candidate);
        return fits();
      });
      book.height=Math.min(maxH,needed+Math.ceil(typeSize*.5));
    }
    hide();
  }
  function select(book) {
    if(current===book)return;
    if(current)current.node.classList.remove('out');
    current=book;
    box.hidden=false;
    const summary=book.node.querySelector('summary');
    origin=summary.getBoundingClientRect();
    // Measure once per book. Reading these on every frame forces a layout.
    shelfX=origin.left+origin.width*.5-document.documentElement.clientWidth*.5;
    shelfY=origin.top-box.getBoundingClientRect().top-rig.offsetTop;
    const style=getComputedStyle(book.node);
    for(const key of ['--cloth','--type','--art'])box.style.setProperty(key,style.getPropertyValue(key));
    spine.replaceChildren(...summary.cloneNode(true).childNodes);
    book.node.classList.add('out');
    dimensions(book.width,book.height);
    const stamp=document.createElement('span');
    stamp.textContent='Gatien Ricotier  /  '+String(book.n+1).padStart(2,'0');
    const caption=document.createElement('strong');
    caption.textContent=book.short;
    board.classList.toggle('cartan',book.id==='shelf-4-3');
    board.replaceChildren(stamp,caption,book.print);
    setText(book);
    controls.querySelector('#prev').disabled=book.n===0;
    controls.querySelector('#next').disabled=book.n===books.length-1;
  }
  function hide(){
    if(current)current.node.classList.remove('out');
    current=null;
    box.hidden=true;
    box.inert=true;
  }
  function draw(book,phase,pan=0) {
    select(book);
    // Show the cover for a good third of the travel, in both directions.
    const turn=smoothRange(phase,.025,.22);
    const reach=smoothRange(phase,0,.25);
    const opening=smoothRange(phase,.6,1);
    const dx=shelfX,dy=shelfY;
    const x=dx*(1-reach);
    // Centre the binding vertically before the corners reach their full span.
    const y=dy*(1-smoothRange(phase,0,.21))+opening*book.extra*(.5-pan);
    const scale=origin.width/(stacked?w:h);
    const clearance=1-.26*Math.sin(Math.PI*turn)-.16*Math.sin(Math.PI*opening);
    const target=book.coverScale+(1-book.coverScale)*opening;
    const sy=(scale+(target-scale)*reach)*clearance;
    const sz=origin.height/thick+(1-origin.height/thick)*reach;
    // The face turns out of the shelf, then the first page pivots around
    // the binding. Keep the closed cover centred for either orientation.
    const rotation=stacked?'rotateX('+(-90+90*turn)+'deg)':
      'rotateZ('+(-90+90*turn)+'deg) rotateY('+(90-90*turn)+'deg)';
    const offset=-.5*(stacked?h:w)*turn*(1-opening);
    rig.style.transform='translate('+x+'px,'+y+'px) perspective('+Math.max(2950,w*6)+'px) '+
      rotation+' scale3d('+sy+','+sy+','+sz+') translate'+(stacked?'Y':'X')+'('+offset+'px)';
    hinge.style.transform=stacked?'rotateX('+(-180*(1-opening))+'deg)':'rotateY('+(180*(1-opening))+'deg)';
    box.style.setProperty('--shade',.84*reach);
    controls.style.opacity=opening;
    box.inert=opening<.97;
  }
  return {draw,hide,size};
}
