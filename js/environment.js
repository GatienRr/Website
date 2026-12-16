// The room and the DOM exhibits use CSS coordinates. Distance increases
// towards the stage, so world Z is the negative of that distance.
function hallSurfaces(){
  const faces=[];
  function face(name,origin,across,down,u=0,v=0,w=1,h=1,light=1){
    faces.push({name,origin,across,down,u,v,w,h,light});
  }
  function left(name,x,top,start,length,height,repeat=1,u=0){
    face(name,[x,top,-start],[0,0,-length],[0,height,0],u,0,repeat);
  }
  function front(name,x,y,d,w,h,light=1){
    face(name,[x,y,-d],[w,0,0],[0,h,0],0,0,1,1,light);
  }
  function top(name,x,y,d,w,depth,repeat=1,light=1){
    face(name,[x,y,-d],[w,0,0],[0,0,depth],0,0,1,repeat,light);
  }

  top('floor',-1500,645,12000,3000,15000,8,1.03);
  top('ceiling',-1500,-770,12000,3000,15000,8,1.04);
  front('window',-1500,-770,12000,3000,1415);
  for(let i=0;i<6;i++){
    const d=i*2500-3000;
    face('wall',[1500,-714,-d-2500],[0,0,2500],[0,1290,0],(i*3%5)/5);
    if(i===1){
      // A single pane frames the spire over the lab bench.
      left('lab',-1500,-770,d,500,1415,.2);
      left('labWindow',-1500,-770,d+500,500,1415);
      left('lab',-1500,-770,d+1000,1500,1415,.6,.4);
    }else left('lab',-1500,-770,d,2500,1415);
  }
  // Oak frames project slightly from the books. Use the same four cuts
  // of wood for the narrow front edges and illuminated undersides.
  function trim(post,position,thickness,reach){
    const length=post?1415:15000;
    const axis=post?[0,length,0]:[0,0,-length];
    function point(a,b){
      return [1500-b,post?-770:position+a,post?position-a:3000];
    }
    function facet(a,b,c,d,cut,light){
      const start=point(a,b);
      const cross=point(c,d).map((value,k)=>value-start[k]);
      face('oak',start,axis,cross,0,cut*.25+.012,length/990,.226,light);
    }
    facet(0,0,0,reach,2,post?.92:1.04);
    facet(0,reach,thickness,reach,post?1:0,1);
    facet(thickness,reach,thickness,0,post?2:3,post?.89:.99);
  }
  trim(false,-770,56,35);
  trim(false,576,69,32);
  for(let i=0;i<6;i++)trim(false,-519+i*215,20,27);
  for(let i=0;i<=30;i++)trim(true,Math.min(3000,Math.max(-11972,3014-i*500)),28,38);

  left('drawers',-1060,180,-3000,12500,465,5);
  left('worktop',-1040,150,-3000,12500,30,10);
  face('worktop',[-1500,150,3000],[0,0,-12500],[460,0,0],0,0,10);
  front('drawers',-1500,180,9500,440,465);
  // Monitor foot and a keyboard laid flat on the work surface.
  left('alloy',-1300,20,3020,160,130);
  left('alloy',-1180,138,2890,420,12);
  top('alloy',-1410,138,3310,230,420);
  face('keyboard',[-1162,147,-2875],[0,0,-450],[116,0,0]);
  for(const d of [5270,6790,8300]){
    left('alloy',-1190,135,d-425,850,15);
    top('alloy',-1340,135,d+425,150,850);
  }

  // The screen hangs over three shallow steps, with space for the lectern.
  front('slats',-1120,-770,11850,2240,1415);
  for(let i=0;i<3;i++){
    const x=1410-i*65, y=585-i*60, d=10620+i*135;
    front('riser',-x,y,d,2*x,60);
    top('oak',-x,y,12000,2*x,12000-d,1,1.05);
  }
  front('lectern',-1200,12,11150,239,453);

  // Alpha textures last, so the transparent areas expose the room behind.
  for(let d=10100;d>=-2000;d-=2900)front('lamp',-250,-770,d,500,555);
  for(const [d,length,u] of [[-3000,2500,0],[-500,2500,0],[3730,970,.08],
        [5890,280,.464],[7385,310,.875],[8930,510,.27]]){
    left('instruments',-1210,-380,d,length,530,length/2500,u);
  }
  return faces;
}

function libraryBackdrop(stage) {
  const materials={wall:makeBayTexture(),oak:makeShelfOak(),...makeHallTextures(),...makeLabTextures()};
  const faces=hallSurfaces();
  let canvas=document.createElement('canvas');
  canvas.className='environment';
  stage.before(canvas);
  let draw=window.createGalleryGL?.(canvas,materials,faces);
  let cacheKey,gpu=!!draw;
  function fallback(){
    const flat=canvas.cloneNode();
    canvas.replaceWith(flat);
    canvas=flat;
    gpu=false;
    cacheKey=null;
    draw=softwareHall(canvas,materials,faces);
    window.dispatchEvent(new Event('resize'));
  }
  if(draw)canvas.addEventListener('webglcontextlost',fallback,{once:true});
  else fallback();
  return function(width,height,focal,view){
    const key=[width,height,focal,...view].join();
    if(cacheKey===key)return;
    const scale=gpu?Math.min(devicePixelRatio,1.5,2560/width):Math.min(1,1240/width);
    if(canvas.width!==Math.round(width*scale))canvas.width=Math.round(width*scale);
    if(canvas.height!==Math.round(height*scale))canvas.height=Math.round(height*scale);
    draw(width,height,focal,view);
    cacheKey=key;
  };
}

// Canvas fallback. Clip each rectangle against the eye, then interpolate
// u/depth and v/depth along each scanline in the projected polygon.
function softwareHall(canvas,materials,faces){
  const textures={};
  for(const [name,source] of Object.entries(materials)){
    const {width:w,height:h}=source;
    const data=source.getContext('2d').getImageData(0,0,w,h).data;
    textures[name]={w,h,pixels:new Uint32Array(data.buffer)};
  }
  const ctx=canvas.getContext('2d',{alpha:false});
  const mix=(a,b,t)=>a.map((v,k)=>v+(b[k]-v)*t);
  let frame,pixels,depth;
  return function(width,height,focal,[cx,cy,d,yaw,pitch]){
    const {width:w,height:h}=canvas;
    if(frame?.width!==w || frame.height!==h){
      frame=ctx.createImageData(w,h);
      pixels=new Uint32Array(frame.data.buffer);
      depth=new Float32Array(w*h);
    }
    depth.fill(0);
    pixels.fill(0xffdddede);
    const f=focal*w/width;
    const ca=cos(yaw*PI/180),sa=sin(yaw*PI/180);
    const cp=cos(pitch*PI/180),sp=sin(pitch*PI/180);
    for(const face of faces){
      const texture=textures[face.name];
      const corners=[[0,0],[1,0],[1,1],[0,1]].map(([u,v])=>{
        const point=face.origin.map((o,k)=>o+u*face.across[k]+v*face.down[k]);
        const x=point[0]-cx,y=point[1]-cy,z=point[2]+d;
        const forward=x*sa-z*ca;
        return [x*ca+z*sa,y*cp-forward*sp,forward*cp+y*sp,
          (face.u+u*face.w)*texture.w,(face.v+v*face.h)*texture.h];
      });
      const poly=[];
      for(let i=0;i<4;i++){
        const a=corners[i],b=corners[(i+1)%4];
        if(a[2]>=10)poly.push(a);
        if((a[2]>=10)!==(b[2]>=10))poly.push(mix(a,b,(10-a[2])/(b[2]-a[2])));
      }
      if(poly.length<3)continue;
      const edges=poly.map(([x,y,z,u,v])=>[w/2+x*f/z,h/2+y*f/z,1/z,u/z,v/z]);
      if(edges.every(p=>p[0]<0)||edges.every(p=>p[0]>w))continue;
      const rows=edges.map(p=>p[1]);
      const first=Math.max(0,Math.ceil(Math.min(...rows)-.5));
      const last=Math.min(h,Math.ceil(Math.max(...rows)-.5));
      for(let j=first;j<last;j++){
        let left,right;
        for(let i=0;i<edges.length;i++){
          const a=edges[i],b=edges[(i+1)%edges.length];
          if((a[1]>j+.5)===(b[1]>j+.5))continue;
          const p=mix(a,b,(j+.5-a[1])/(b[1]-a[1]));
          if(!left)left=p;
          else if(p[0]<left[0]){right=left;left=p;}
          else right=p;
        }
        if(!right)continue;
        const start=Math.max(0,Math.ceil(left[0]-.5));
        const end=Math.min(w,Math.ceil(right[0]-.5));
        const span=right[0]-left[0];
        for(let i=start,index=j*w+start;i<end;i++,index++){
          const t=(i+.5-left[0])/span;
          const inv=left[2]+t*(right[2]-left[2]);
          if(inv<=depth[index])continue;
          const x=((left[3]+t*(right[3]-left[3]))/inv|0)%texture.w;
          const y=((left[4]+t*(right[4]-left[4]))/inv|0)%texture.h;
          const color=texture.pixels[y*texture.w+x];
          if((color>>>24)<90)continue;
          depth[index]=inv;
          pixels[index]=color|0xff000000;
        }
      }
    }
    ctx.putImageData(frame,0,0);
  };
}
