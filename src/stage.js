import * as T from "three";
import { loadNominal } from "./cad-bundle";
import { CadMeshes, turnScrews } from "./cad-meshes";
import { releaseKeeper } from "./service-motion";

const path = (points) =>
  new T.Shape(points.map(([x, y]) => new T.Vector2(x, y)));
function geometry(spec) {
  if (spec.profile)
    return new T.LatheGeometry(
      spec.profile.map((p) => new T.Vector2(...p)),
      112,
    ).rotateX(Math.PI / 2);
  const shape = path(spec.path);
  shape.holes = spec.holes.map(path);
  return new T.ExtrudeGeometry(shape, {
    depth: spec.depth,
    bevelSize: spec.bevel,
    bevelOffset: spec.offset,
    bevelThickness: spec.bevel,
    bevelSegments: 1,
  });
}
function lettering(spec) {
  const canvas = document.createElement("canvas");
  canvas.width = 1024;
  canvas.height = 128;
  const ctx = canvas.getContext("2d");
  ctx.font = spec.font;
  ctx.textAlign = "center";
  ctx.textBaseline = "middle";
  ctx.fillStyle = "#ffffff99";
  ctx.fillText(spec.text, 512, 69, 1010);
  ctx.fillStyle = spec.ink;
  ctx.fillText(spec.text, 512, 65, 1010);
  const map = new T.CanvasTexture(canvas);
  map.anisotropy = 4;
  return new T.Mesh(
    new T.PlaneGeometry(...spec.size),
    new T.MeshBasicMaterial({ map, transparent: true, depthWrite: false }),
  );
}

const isWebKitMobile =
  typeof navigator !== "undefined" &&
  (/iPad|iPhone|iPod/.test(navigator.userAgent) ||
    (navigator.platform === "MacIntel" && navigator.maxTouchPoints > 1) ||
    (/^((?!chrome|android).)*safari/i.test(navigator.userAgent) &&
      navigator.maxTouchPoints > 0));

export class Stage extends HTMLElement {
  constructor() {
    super();
    this.renderer = new T.WebGLRenderer({ alpha: true, antialias: true });
    this.scene = new T.Scene();
    this.camera = new T.OrthographicCamera(-1, 1, 1, -1, 0.1, 100.1);
    this.camera.position.z = 50;
    const depthTexture = new T.DepthTexture(1, 1);
    depthTexture.type = T.UnsignedIntType;
    depthTexture.minFilter = T.NearestFilter;
    depthTexture.magFilter = T.NearestFilter;
    this.target = new T.WebGLRenderTarget(1, 1, {
      depthTexture,
      // Apple WebKit/Metal fails to resolve multisampled DepthTexture cleanly;
      // render directly into a crisp Retina (2x) non-MSAA FBO on iOS/iPadOS.
      samples: isWebKitMobile ? 0 : 4,
    });
    this.post = new T.Scene();
    this.ortho = new T.OrthographicCamera(-1, 1, 1, -1, 0, 2);
    this.named = new Map();
    this.raycaster = new T.Raycaster();
    this.crownBox = new T.Box3();
  }
  connectedCallback() {
    this.addEventListener("pointerdown", this.pick);
    this.addEventListener("pointermove", this.hover);
    this.append(this.renderer.domElement);
    this.observer = new ResizeObserver(() => {
      this.renderer.setPixelRatio(Math.min(2, devicePixelRatio));
      this.renderer.setSize(this.clientWidth, this.clientHeight);
      const pw = Math.max(1, this.renderer.domElement.width);
      const ph = Math.max(1, this.renderer.domElement.height);
      this.target.setSize(pw, ph);
      if (this.pass) this.pass.uniforms.resolution.value.set(pw, ph);
      const size = { width: this.clientWidth, height: this.clientHeight };
      const { size: old, lastFrame: frame } = this;
      this.size = size;
      // Resizing clears the canvas and Elm only answers on the next tick.
      // Redraw before the browser paints, or every step flashes blank.
      if (this.root && frame && old?.width && old.height)
        this.frame = {
          ...frame,
          width: (frame.width * size.width) / old.width,
          height: (frame.height * size.height) / old.height,
        };
      this.send("viewport", size);
    });
    this.observer.observe(this);
  }
  disconnectedCallback() {
    this.request = null;
    cancelAnimationFrame(this.glowPending);
    this.glowPending = 0;
    this.removeEventListener("pointerdown", this.pick);
    this.removeEventListener("pointermove", this.hover);
    this.observer?.disconnect();
    this.dispose();
    this.target.dispose();
    this.renderer.dispose();
  }
  dispose() {
    this.scene.traverse((o) => {
      o.geometry?.dispose();
      o.material?.map?.dispose();
      o.material?.dispose();
    });
    this.scene.clear();
    this.named.clear();
  }
  send(name, detail) {
    this.dispatchEvent(new CustomEvent(name, { detail }));
  }
  set world(world) {
    if (world.worldKey && world.worldKey === this.worldKey && this.request) {
      return;
    }
    this.worldKey = world.worldKey || null;
    this.request = world;
    this.error?.remove();
    this.dispose();
    this.root = null;
    this.cad = null;
    this.lastFrame = null;
    this.renderer.clear();
    if (!world.cad) {
      this.buildWorld(world);
      return;
    }
    loadNominal(world.cad, world.bundle || "./cad-nominal")
      .then((bundle) => {
        if (this.request !== world) return;
        this.cad = new CadMeshes(world, bundle, this.named);
        this.buildWorld(world);
        if (this.cad.pieces.size)
          throw new Error("CAD members left out of this view");
        const palletScrews = world.cad.parts.find(
          (p) => p.id === "pallet-screws",
        );
        this.screwAxes = palletScrews
          ? palletScrews.datums
              .filter((d) => d.kind === "axis")
              .map((d) => d.origin)
          : [];
        this.screws = this.cad.entries
          .filter((e) => e.id === "pallet-screws")
          .map((e) => e.mesh);
        if (this.lastFrame) this.frame = this.lastFrame;
      })
      .catch((error) => {
        if (this.request !== world) return;
        this.dispose();
        this.root = null;
        this.error = document.createElement("p");
        this.error.className = "cad-error";
        this.error.textContent =
          error.message + ". Run npm run elm and reload.";
        this.prepend(this.error);
        console.error(error);
      });
  }
  buildWorld({ layers, programs }) {
    this.lettering = [];
    this.root = new T.Group();
    this.fitKey = null;
    this.scene.add(this.root);
    if (!this.pass) {
      this.pass = new T.ShaderMaterial({
        uniforms: {
          img: { value: this.target.texture },
          depth: { value: this.target.depthTexture },
          scale: { value: new T.Vector2() },
          resolution: {
            value: new T.Vector2(
              Math.max(1, this.renderer.domElement.width),
              Math.max(1, this.renderer.domElement.height),
            ),
          },
          diagram: { value: false },
        },
        vertexShader: programs.postVertex,
        fragmentShader: programs.postFragment,
      });
      this.post.add(new T.Mesh(new T.PlaneGeometry(2, 2), this.pass));
    }
    const diagram = this.pass.uniforms.diagram;
    const spot = (this.spot = { value: new T.Vector2() });

    this.discMaterials = new Set();
    this.discOpacity = 1;
    for (const layer of layers) {
      const materials = new Map();
      const highlight = { value: 0 };
      function material({
        color,
        finish,
        centerX = 0,
        centerY = 0,
        stamp = null,
        head = 0,
        rimRadius = 0,
      }) {
        const key = [color, finish, centerX, centerY, stamp?.uuid, head].join(
          ":",
        );
        if (!materials.has(key))
          materials.set(
            key,
            new T.ShaderMaterial({
              side: finish === 12 ? T.FrontSide : T.DoubleSide,
              transparent: finish === 12,
              depthWrite: finish !== 12,
              uniforms: {
                base: { value: new T.Color(color).convertLinearToSRGB() },
                finish: { value: finish },
                turnCenter: { value: new T.Vector2(centerX, centerY) },
                crownPlane: { value: head },
                discFade: { value: 0 },

                rimRadius: { value: rimRadius },
                engraved: { value: !!stamp },
                engraving: { value: stamp },
                highlight,
                diagram,
                spot,
                pigment: {
                  value: new T.Color(
                    layer.color ?? 0xc6c8cc,
                  ).convertLinearToSRGB(),
                },
              },
              vertexShader: programs.vertex,
              fragmentShader: programs.fragment,
            }),
          );
        return materials.get(key);
      }
      const build = (spec) => {
        if (spec.cadStep != null) return this.cad.build(spec.cadStep, material);
        let obj;
        if (spec.children) {
          obj = new T.Group();
          for (const child of spec.children) obj.add(build(child));
        } else if (spec.text != null) {
          obj = lettering(spec);
          this.lettering.push(obj);
        } else obj = new T.Mesh(geometry(spec), material(spec));
        if (spec.position) obj.position.fromArray(spec.position);
        if (spec.scale) obj.scale.fromArray(spec.scale);
        if (spec.rotation) obj.rotation.fromArray(spec.rotation);
        if (spec.name) {
          obj.name = spec.name;
          this.named.set(obj.name, obj);
        }
        return obj;
      };
      const o = build(layer);
      if (this.cad && (layer.key === "5" || layer.key === "12")) {
        o.traverse((obj) => {
          if (
            !obj.isMesh ||
            (obj.userData.cadId === "day-disk-star" && !obj.userData.dayFace)
          )
            return;
          this.discMaterials.add(obj.material);
          obj.renderOrder = obj.userData.cadId ? 1 : 2;
        });
      }

      o.userData = {
        id: layer.id,
        key: layer.key,
        offset: layer.offset,
        highlight,
      };
      this.root.add(o);
    }
    this.beaconsGroup = new T.Group();
    this.beaconsGroup.userData = { isBeacons: true };
    this.beaconKey = "";
    this.root.add(this.beaconsGroup);
    this.crowns = [];
    this.root.traverse((o) => o.name === "crown" && this.crowns.push(o));
  }
  syncBeacons(beacons, layout, spacing) {
    const list = beacons ?? [];
    const key = list.map((b) => `${b.id}:${b.color}:${b.dry}`).join("|");
    if (key !== this.beaconKey) {
      this.beaconKey = key;
      for (const child of [...this.beaconsGroup.children]) {
        child.traverse((o) => {
          o.geometry?.dispose();
          o.material?.dispose();
        });
        this.beaconsGroup.remove(child);
      }
      for (const b of list) {
        const marker = new T.Group();
        marker.userData = { beacon: b };
        const mat = new T.MeshBasicMaterial({
          color: b.color,
          side: T.DoubleSide,
          transparent: true,
          opacity: 0.94,
          depthTest: false,
        });
        const haloMat = new T.MeshBasicMaterial({
          color: b.color,
          side: T.DoubleSide,
          transparent: true,
          opacity: 0.34,
          depthTest: false,
        });
        if (b.dry) {
          const ring = new T.Mesh(new T.RingGeometry(0.32, 0.47, 28), mat);
          ring.renderOrder = 12;
          const slash = new T.Mesh(new T.PlaneGeometry(0.76, 0.11), mat);
          slash.rotation.z = Math.PI / 4;
          slash.renderOrder = 13;
          marker.add(ring, slash);
        } else {
          const halo = new T.Mesh(new T.RingGeometry(0.28, 0.5, 28), haloMat);
          halo.renderOrder = 11;
          const ring = new T.Mesh(new T.RingGeometry(0.22, 0.32, 28), mat);
          ring.renderOrder = 12;
          const pin = new T.Mesh(
            new T.CylinderGeometry(0.035, 0.035, 0.52, 8).rotateX(Math.PI / 2),
            mat,
          );
          pin.position.z = b.dir * 0.26;
          pin.renderOrder = 12;
          const drop = new T.Mesh(new T.SphereGeometry(0.18, 16, 12), mat);
          drop.position.z = b.dir * 0.52;
          drop.renderOrder = 13;
          marker.add(halo, ring, pin, drop);
        }
        this.beaconsGroup.add(marker);
      }
    }
    for (const marker of this.beaconsGroup.children) {
      const b = marker.userData.beacon;
      const offset = layout ? (layout[b.step] ?? 0) : 0;
      marker.position.set(
        b.x / 1.37,
        b.y / 1.37,
        b.z / 1.37 - 1.48 + offset * spacing,
      );
    }
  }
  set frame(f) {
    this.lastFrame = f;
    const { root, camera } = this;
    if (!root) return;
    this.spot.value.fromArray(f.spot ?? [0, 0]);

    const opacity = f.discOpacity ?? 1;
    if (opacity !== this.discOpacity) {
      this.discOpacity = opacity;
      for (const mat of this.discMaterials) {
        mat.visible = opacity > 0;
        if (!mat.isShaderMaterial) {
          mat.opacity = opacity;
          continue;
        }
        mat.uniforms.discFade.value = 1 - opacity;
        const transparent = opacity < 1;
        if (mat.transparent !== transparent) {
          mat.transparent = transparent;
          mat.depthWrite = !transparent;
          mat.side = transparent ? T.FrontSide : T.DoubleSide;
          mat.needsUpdate = true;
        }
      }
    }
    if (this.cad && f.screwTurn != null)
      for (const mesh of this.screws)
        turnScrews(mesh, this.screwAxes, f.screwTurn);
    this.numbered = f.numbered;
    root.rotation.set(...f.rotation, "YXZ");
    root.position.fromArray(f.position);
    root.scale.set(1, 1, 1);
    this.pass.uniforms.diagram.value = !!f.diagram;
    for (const item of this.lettering) item.visible = !f.diagram;
    // A fresh selection flashes briefly; nothing stays tinted.
    if (f.selected !== this.glowId) {
      this.glowId = f.selected;
      this.glowStart = performance.now();
    }
    const since = (performance.now() - this.glowStart) / 1000;
    const flash = since < 0.9 ? 3.6 * Math.exp(-since / 0.2) : 0;
    // Elm sets a new frame on every tick while it animates. Only redraw the
    // fading flash on ticks Elm leaves idle, so no tick renders twice.
    cancelAnimationFrame(this.glowPending);
    this.glowPending = 0;
    let glowing = false;
    const targets = f.targets ?? (f.target ? [f.target] : []);
    for (const l of root.children) {
      if (l.userData.isBeacons) continue;
      const offset = f.layout ? f.layout[l.userData.key] : l.userData.offset;
      l.visible =
        offset != null &&
        !f.hidden.includes(l.userData.id) &&
        !f.hidden.includes(l.userData.key);
      l.position.z = (offset ?? 0) * f.spacing;
      l.userData.highlight.value =
        l.userData.key === "55" && f.crownFlash > 0
          ? 0.65 * f.crownFlash
          : targets.includes(l.userData.key)
            ? 0.46
            : l.userData.id === f.selected || l.userData.key === f.selected
              ? f.tint * flash
              : 0;
      glowing ||=
        flash > 0 &&
        (l.userData.id === f.selected || l.userData.key === f.selected);
    }
    this.syncBeacons(f.beacons, f.layout, f.spacing);
    if (glowing)
      this.glowPending = requestAnimationFrame(() => {
        this.glowPending = 0;
        if (this.lastFrame) this.frame = this.lastFrame;
      });
    for (const [key, visible] of Object.entries(f.pose.visibility ?? {})) {
      const o = this.named.get(key);
      if (o) o.visible = visible;
    }
    for (const [key, angle] of Object.entries(f.pose.angles ?? {})) {
      const o = this.named.get(key);
      if (o) o.rotation.z = angle;
    }
    this.cad?.pose(f.pose, f.releasePawls);
    const keeper = this.named.get("shock-spring");
    if (keeper && f.shockRelease != null) releaseKeeper(keeper, f.shockRelease);
    const selected =
      f.fit && root.children.find((l) => l.userData.key === f.fit);
    if (selected) {
      if (this.fitKey !== f.fit) {
        const pos = root.position.clone(),
          rotation = root.rotation.clone();
        root.position.set(0, 0, 0);
        root.rotation.set(0, 0, 0);
        root.updateMatrixWorld(true);
        const bounds = new T.Box3().setFromObject(selected, true);
        this.center = bounds.getCenter(new T.Vector3());
        const size = bounds.getSize(new T.Vector3());
        this.magnification = 16.5 / Math.max(0.05, size.x, size.y, size.z);
        this.fitKey = f.fit;
        root.rotation.copy(rotation);
        root.position.copy(pos);
      }
      root.scale.multiplyScalar(this.magnification);
      root.position.sub(
        this.center
          .clone()
          .applyQuaternion(root.quaternion)
          .multiplyScalar(this.magnification),
      );
    } else {
      this.fitKey = null;
    }
    camera.right = f.width / 2;
    camera.left = -camera.right;
    camera.top = f.height / 2;
    camera.bottom = -camera.top;
    camera.updateProjectionMatrix();
    this.pass.uniforms.scale.value.set(1 / f.width, 1 / f.height);
    this.renderScene();
  }
  renderScene(output = null) {
    this.renderer.setRenderTarget(this.target);
    this.renderer.render(this.scene, this.camera);
    this.renderer.setRenderTarget(output);
    this.renderer.render(this.post, this.ortho);
  }
  // Give small screens a usable grab target without stealing picks from neighboring parts.
  crownAt(e, rect) {
    const cap = this.named.get("crown-cap");
    if (!cap?.geometry || this.numbered) return;
    for (let p = cap; p; p = p.parent) if (!p.visible) return;
    if (!cap.geometry.boundingBox) cap.geometry.computeBoundingBox();
    const center = cap.geometry.boundingBox.getCenter(new T.Vector3());
    cap.localToWorld(center).project(this.camera);
    const dx = e.clientX - rect.left - ((1 + center.x) * rect.width) / 2;
    const dy = e.clientY - rect.top - ((1 - center.y) * rect.height) / 2;
    if (Math.hypot(dx, dy) <= 22) return cap;
  }
  hitTest(e, rect) {
    this.raycaster.setFromCamera(
      {
        x: ((e.clientX - rect.left) * 2) / rect.width - 1,
        y: 1 - ((e.clientY - rect.top) * 2) / rect.height,
      },
      this.camera,
    );
    return (
      this.raycaster
        .intersectObjects(
          this.root.children.filter((l) => l.visible && !l.userData.isBeacons),
          true,
        )
        .find(({ object }) => {
          for (let p = object; p; p = p.parent) if (!p.visible) return false;
          return true;
        })?.object ?? this.crownAt(e, rect)
    );
  }
  // Hovering only changes the cursor over the crown. Skip the full-scene
  // raycast unless the pointer is near the crown's projected bounds.
  nearCrown(e, rect) {
    const box = this.crownBox.makeEmpty();
    for (const crown of this.crowns) box.expandByObject(crown);
    if (box.isEmpty()) return false;
    let left = Infinity,
      right = -Infinity,
      top = Infinity,
      bottom = -Infinity;
    const corner = new T.Vector3();
    for (let i = 0; i < 8; i++) {
      corner
        .set(
          i & 1 ? box.max.x : box.min.x,
          i & 2 ? box.max.y : box.min.y,
          i & 4 ? box.max.z : box.min.z,
        )
        .project(this.camera);
      const x = rect.left + ((1 + corner.x) * rect.width) / 2;
      const y = rect.top + ((1 - corner.y) * rect.height) / 2;
      left = Math.min(left, x);
      right = Math.max(right, x);
      top = Math.min(top, y);
      bottom = Math.max(bottom, y);
    }
    return (
      e.clientX >= left - 22 &&
      e.clientX <= right + 22 &&
      e.clientY >= top - 22 &&
      e.clientY <= bottom + 22
    );
  }
  hover = (e) => {
    if (!this.root) return;
    if (e.buttons) {
      this.style.cursor = this.overCrown ? "grabbing" : "";
      return;
    }
    const rect = this.getBoundingClientRect();
    if (!rect.width || !rect.height) return;
    let isCrown = false;
    if (this.nearCrown(e, rect))
      for (let o = this.hitTest(e, rect); o && !o.userData.id; o = o.parent) {
        if (o.name === "crown") {
          isCrown = true;
          break;
        }
      }
    this.overCrown = isCrown;
    this.style.cursor = isCrown ? "grab" : "";
  };
  pick = (e) => {
    if (!this.root) return;
    this.setPointerCapture(e.pointerId);
    const rect = this.getBoundingClientRect();
    let o = this.hitTest(e, rect);
    const names = [];
    while (o && !o.userData.id) {
      if (o.name) names.push(o.name);
      o = o.parent;
    }
    this.send("pick", {
      layer: (this.numbered ? o?.userData.key : o?.userData.id) || "",
      names,
      x: e.clientX,
      y: e.clientY,
      id: e.pointerId,
      button: e.button,
      shift: e.shiftKey,
      left: rect.left,
      top: rect.top,
    });
  };
}
