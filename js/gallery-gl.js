// Static room geometry shares the CSS scene's axes (positive Y is down).
// Interactive exhibits live in CSS, with exactly the same camera.
window.createGalleryGL = function(canvas, textures, faces) {
  const gl = canvas.getContext('webgl2', {alpha:false, antialias:true});
  if (!gl) return null;

  const program = gl.createProgram();
  function attach(type, code) {
    const shader = gl.createShader(type);
    gl.shaderSource(shader, code);
    gl.compileShader(shader);
    gl.attachShader(program, shader);
    gl.deleteShader(shader);
  }
  attach(gl.VERTEX_SHADER, `#version 300 es
    layout(location=0) in vec3 point;
    layout(location=1) in vec3 surface;
    uniform vec2 projection;
    uniform vec3 eye;
    uniform vec4 turn;
    out vec3 material;
    out float height;
    void main() {
      vec3 p=point-eye;
      float x=p.x*turn.x+p.z*turn.y;
      float z=p.x*turn.y-p.z*turn.x;
      float y=p.y*turn.z-z*turn.w;
      float depth=z*turn.z+p.y*turn.w;
      gl_Position=vec4(x*projection.x,-y*projection.y,1.001*depth-20.01,depth);
      material=surface;
      height=point.y;
    }`);
  attach(gl.FRAGMENT_SHADER, `#version 300 es
    precision highp float;
    uniform sampler2D atlas;
    in vec3 material;
    in float height;
    out vec4 color;
    void main() {
      vec4 texel=texture(atlas,material.xy);
      if(texel.a<.02)discard;
      float falloff=smoothstep(370.,780.,abs(height+38.));
      float air=smoothstep(2600.,15400.,1./gl_FragCoord.w);
      vec3 rgb=texel.rgb*material.z*(1.-falloff*.055);
      color=vec4(mix(rgb,vec3(1.,.975,.925)*texel.a,air*.10),texel.a);
    }`);
  gl.linkProgram(program);
  if (!gl.getProgramParameter(program,gl.LINK_STATUS)) {
    console.warn(gl.getProgramInfoLog(program));
    return null;
  }
  gl.useProgram(program);
  const eye=gl.getUniformLocation(program,'eye');
  const turn=gl.getUniformLocation(program,'turn');
  const projection=gl.getUniformLocation(program,'projection');
  const ext=gl.getExtension('EXT_texture_filter_anisotropic');
  const anisotropy=ext && Math.min(4,gl.getParameter(ext.MAX_TEXTURE_MAX_ANISOTROPY_EXT));
  gl.pixelStorei(gl.UNPACK_PREMULTIPLY_ALPHA_WEBGL,true);
  const vertices=[], batches=[];
  let first=0;
  function batch(image,repeat=true) {
    const texture=gl.createTexture();
    gl.bindTexture(gl.TEXTURE_2D,texture);
    gl.texImage2D(gl.TEXTURE_2D,0,gl.RGBA,gl.RGBA,gl.UNSIGNED_BYTE,image);
    gl.generateMipmap(gl.TEXTURE_2D);
    gl.texParameteri(gl.TEXTURE_2D,gl.TEXTURE_MIN_FILTER,gl.LINEAR_MIPMAP_LINEAR);
    if(!repeat){
      gl.texParameteri(gl.TEXTURE_2D,gl.TEXTURE_WRAP_S,gl.CLAMP_TO_EDGE);
      gl.texParameteri(gl.TEXTURE_2D,gl.TEXTURE_WRAP_T,gl.CLAMP_TO_EDGE);
    }
    if(ext && repeat) gl.texParameterf(gl.TEXTURE_2D,ext.TEXTURE_MAX_ANISOTROPY_EXT,anisotropy);
    const end=vertices.length/6;
    batches.push({texture,first,count:end-first});
    first=end;
  }
  function quad(origin,across,down,u=0,v=0,w=1,h=1,light=1) {
    for (const [a,b] of [[0,0],[1,0],[1,1],[0,0],[1,1],[0,1]]) {
      for(let j=0;j<3;j++) vertices.push(origin[j]+a*across[j]+b*down[j]);
      vertices.push(u+w*a,v+h*b,light);
    }
  }

  for(const name of new Set(faces.map(face=>face.name))){
    for(const f of faces){
      if(f.name===name)quad(f.origin,f.across,f.down,f.u,f.v,f.w,f.h,f.light);
    }
    batch(textures[name],!['lamp','lectern','window','keyboard'].includes(name));
  }

  gl.bindBuffer(gl.ARRAY_BUFFER,gl.createBuffer());
  gl.bufferData(gl.ARRAY_BUFFER,new Float32Array(vertices),gl.STATIC_DRAW);
  for(let i=0;i<2;i++) {
    gl.enableVertexAttribArray(i);
    gl.vertexAttribPointer(i,3,gl.FLOAT,false,24,i*12);
  }
  gl.enable(gl.DEPTH_TEST);
  gl.blendFunc(gl.ONE,gl.ONE_MINUS_SRC_ALPHA);
  gl.clearColor(.86,.82,.76,1);
  return function draw(width,height,focal,[x,y,distance,yawDegrees,pitchDegrees]) {
    const angle=yawDegrees*Math.PI/180;
    gl.viewport(0,0,canvas.width,canvas.height);
    gl.uniform2f(projection,2*focal/width,2*focal/height);
    gl.uniform3f(eye,x,y,-distance);
    const pitch=pitchDegrees*Math.PI/180;
    gl.uniform4f(turn,Math.cos(angle),Math.sin(angle),Math.cos(pitch),Math.sin(pitch));
    gl.clear(gl.COLOR_BUFFER_BIT|gl.DEPTH_BUFFER_BIT);
    gl.enable(gl.BLEND);
    for(const batch of batches) {

      gl.bindTexture(gl.TEXTURE_2D,batch.texture);
      gl.drawArrays(gl.TRIANGLES,batch.first,batch.count);
    }
    gl.disable(gl.BLEND);
  };
};

