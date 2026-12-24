import * as T from "three";
import { arrived } from "./cad-bundle";
import { Stage } from "./stage";

// One camera per photograph. Rows map the rotated movement plane to
// pixel x, pixel y and homogeneous scale. No individual part is warped.
const cameras = {
  plate: [
    38.96149, -0.24077, 399.666, 0.08104, -39.19972, 405.327, 0.0001212,
    -0.0003584,
  ],
  click: [
    39.04724, -0.10889, 398.931, -0.14437, -39.17206, 405.5, -0.000147,
    -0.000046,
  ],
  rotor: [
    37.41383, 0.16903, 397, -0.14339, -37.72416, 402.6, -0.00039, 0.000195,
  ],
  disk: [
    40.84729, 0.56212, 417.14722, -1.17644, -40.77773, 429.8926, -0.00188,
    0.0019444,
  ],
  fork: [24.15122, 97.49239, 282.155, 92.81535, -21.92651, -186.03],
  pawl: [144.41718, 0.0764, 269.417, 0.0764, -144.41718, 244.151],
};

// Photographs taken off-axis also show the edge of a part. Pixels right and
// down per unit below the part's top face, which stays where it was registered.
const leans = { fork: { part: "pallet-cock", x: 0, y: 78 } };

function register(stage, id, w, h) {
  const [a, b, c, d, e, f, g = 0, k = 0, q = 1] = cameras[id];
  const { camera, root } = stage;
  if (id === "pawl") {
    const eye = stage.cad.entries.find((entry) => entry.id === "magic-lever");
    root.position
      .copy(eye.origin)
      .applyQuaternion(root.quaternion)
      .multiplyScalar(-1 / 1.37);
  }
  const depth = id === "rotor" ? -0.014 * 1.37 : 0;
  const z = 1 + camera.position.z * depth;
  const sx = 2 / w,
    sy = 2 / h;
  const lean = leans[id];
  let lx = 0,
    ly = 0,
    rise = 0;
  if (lean) {
    root.updateWorldMatrix(true, true);
    const { mesh } = stage.cad.entries.find((entry) => entry.id === lean.part);
    lx = -lean.x * sx;
    ly = lean.y * sy;
    rise = camera.position.z - new T.Box3().setFromObject(mesh, true).max.z;
  }
  camera.projectionMatrix.set(
    a * sx - g,
    b * sx - k,
    (c * sx - q) * depth + lx,
    (c * sx - q) * z + lx * rise,
    g - d * sy,
    k - e * sy,
    (q - f * sy) * depth + ly,
    (q - f * sy) * z + ly * rise,
    0,
    0,
    -0.02,
    -1,
    g,
    k,
    q * depth,
    q * z,
  );
  camera.projectionMatrixInverse.copy(camera.projectionMatrix).invert();
  stage.pass.uniforms.scale.value.set(
    Math.hypot(a, d) / w,
    Math.hypot(b, e) / h,
  );
}

const fragmentShader = `
  varying vec2 v;
  uniform sampler2D photo, model;
  uniform float blend, background;
  uniform int mode;
  vec3 sceneAt(vec2 p){
    vec4 s=texture2D(model,p);
    return s.rgb+(1.-s.a)*vec3(background);
  }
  vec2 grey(vec2 p){
    vec3 l=vec3(.299,.587,.114);
    return vec2(dot(texture2D(photo,p).rgb,l),dot(sceneAt(p),l));
  }
  void main(){
    if(mode==0){
      gl_FragColor=vec4(mix(texture2D(photo,v).rgb,sceneAt(v),blend),1.);
      return;
    }
    vec2 pair=grey(v);
    if(mode==1){
      vec2 px=1./vec2(textureSize(photo,0));
      vec2 dx=grey(v+vec2(px.x,0.))-grey(v-vec2(px.x,0.));
      vec2 dy=grey(v+vec2(0.,px.y))-grey(v-vec2(0.,px.y));
      pair=2.*(sqrt(dx*dx+dy*dy)-.039);
    }
    gl_FragColor=vec4(pair.x,pair.y,pair.y,1.);
  }`;

// Hold decoded photos so a comparison never opens on an empty stage.
const photos = new Map();
function photograph(id) {
  if (!photos.has(id)) {
    const image = new Image();
    image.decoding = "sync";
    image.alt = "";
    image.src = `./overlays/${id}.webp`;
    image.loaded = image.decode().then(() => image);
    image.loaded.catch(() => photos.delete(id));
    photos.set(id, image);
  }
  return photos.get(id);
}
const idle = window.requestIdleCallback ?? ((run) => setTimeout(run, 1500));
// The first photo waits its turn behind the model every view needs.
arrived.then(() => idle(() => photograph("rotor")));

class PhotoOverlay extends Stage {
  static observedAttributes = ["mode", "blend", "class"];
  output = new T.WebGLRenderTarget(1, 1, { depthBuffer: false });
  mix = new T.Mesh(
    new T.PlaneGeometry(2, 2),
    new T.ShaderMaterial({
      uniforms: {
        photo: { value: new T.Texture() },
        model: { value: this.output.texture },
        blend: { value: 0.5 },
        background: { value: 1 },
        mode: { value: 0 },
      },
      vertexShader:
        "varying vec2 v; void main(){v=uv; gl_Position=vec4(position.xy,0.,1.);}",
      fragmentShader,
    }),
  );

  connectedCallback() {
    idle(() => Object.keys(cameras).forEach(photograph));
    this.observer = new ResizeObserver(() => {
      clearTimeout(this.resizeTimer);
      this.resizeTimer = setTimeout(() => {
        if (this.root && this.lastFrame) this.renderScene();
      }, 100);
    });
    this.observer.observe(this);
    this.onpointerdown = (event) => {
      if (!this.classList.contains("enlarged") || event.button !== 0) return;
      this.setPointerCapture(event.pointerId);
      const x = this.scrollLeft + event.clientX,
        y = this.scrollTop + event.clientY;
      this.onpointermove = (move) =>
        this.scrollTo(x - move.clientX, y - move.clientY);
    };
    this.onlostpointercapture = () => {
      this.onpointermove = null;
    };
  }

  disconnectedCallback() {
    clearTimeout(this.resizeTimer);
    this.ready = false;
    this.image = null;
    this.mix.material.uniforms.photo.value.dispose();
    this.mix.material.dispose();
    this.mix.geometry.dispose();
    this.output.dispose();
    super.disconnectedCallback();
  }

  set comparison(frame) {
    this.lastFrame = null;
    this.ready = false;
    const image = (this.image = photograph(frame.id));
    // The previous comparison stays up until this one can replace it.
    if (!this.contains(this.renderer.domElement)) this.replaceChildren(image);
    const show = () => {
      if (image !== this.image || this.error) return;
      const photo = this.mix.material.uniforms.photo;
      photo.value.dispose();
      photo.value = new T.Texture(image);
      photo.value.needsUpdate = true;
      this.frame = {
        ...frame,
        width: image.naturalWidth,
        height: image.naturalHeight,
      };
    };
    image.loaded.then(show, () => {
      if (image === this.image)
        this.textContent = "Reference photo unavailable.";
    });
  }

  renderScene() {
    // Once displayed, an image's own width is its size on the page.
    const { naturalWidth: width, naturalHeight: height } = this.image;
    const { id } = this.lastFrame;
    // Match object-fit: contain in physical pixels without moving the camera.
    const zoom = this.classList.contains("enlarged") ? 2 : 1;
    const fit = Math.min(this.clientWidth / width, this.clientHeight / height);
    if (!fit) return;
    const limit = Math.min(
      this.renderer.capabilities.maxTextureSize / Math.max(width, height),
      // Bound the multisampled colour and depth buffers on large displays.
      2560 / Math.sqrt(width * height),
    );
    const scale = Math.min(fit * devicePixelRatio * zoom, limit);
    const w = Math.round(width * scale),
      h = Math.round(height * scale);
    const canvas = this.renderer.domElement;
    if (this.ready && canvas.width === w && canvas.height === h) return;
    this.renderer.setSize(w, h, false);

    // Supersample through the lighting and depth pass, not just geometry.
    // At 2:1 the linear model sampler averages four shaded pixels.
    const sampling = Math.min(2, limit / scale);
    const rw = Math.round(w * sampling),
      rh = Math.round(h * sampling);
    this.target.setSize(rw, rh);
    this.output.setSize(rw, rh);
    register(this, id, width, height);
    super.renderScene(this.output);
    // Only the resolved texture is needed while blending.
    this.target.dispose();
    this.mix.material.uniforms.background.value =
      ({ pawl: 28, fork: 145 }[id] ?? 248) / 255;
    if (!this.contains(canvas)) this.replaceChildren(canvas);
    this.ready = true;
    this.draw();
  }

  attributeChangedCallback(name, old, next) {
    if (!this.ready || old === next) return;
    if (name === "class") {
      this.renderScene();
      this.scrollTo(
        (this.scrollWidth - this.clientWidth) / 2,
        (this.scrollHeight - this.clientHeight) / 2,
      );
    } else this.draw();
  }

  draw() {
    const { mode, blend } = this.mix.material.uniforms;
    mode.value = { edges: 1, colour: 2 }[this.getAttribute("mode")] ?? 0;
    blend.value = Number(this.getAttribute("blend")) / 100;
    this.renderer.setRenderTarget(null);
    this.renderer.render(this.mix, this.ortho);
  }
}
customElements.define("photo-overlay", PhotoOverlay);
