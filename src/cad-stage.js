import * as T from "three";
import { bendClick, releaseKeeper } from "./service-motion";
import { ratchetCycle } from "../cad/ratchet.mjs";
import { nominalKey } from "../cad/bundle.mjs";
import { loadNominal } from "./cad-bundle";
import { returnRig } from "../cad/returns.mjs";
import {
  cadGeometry,
  deformPiece,
  deforms,
  poseJoint,
  metal,
  clickBlade,
  flex,
} from "./cad-meshes";
import { imprint } from "./marks";

const FOCUS_PRESETS = {
  full: { target: [0.0, 0.0, 1.9], distance: 46, theta: 0.72, phi: 0.92 },
  train: {
    target: [0.0, 0.0, 1.55],
    distance: 10.5,
    theta: Math.PI / 2,
    phi: 1.44,
  },
  barrel: {
    target: [-5.1, 4.9, 1.95],
    distance: 14.5,
    theta: Math.PI / 2,
    phi: 1.42,
  },
  plate: {
    target: [0.75, 0.45, 0.5],
    distance: 74,
    theta: -Math.PI / 3,
    phi: 0.08,
  },
  "dial-feet": {
    target: [-12.46, 3.19, 0.76],
    distance: 7.7,
    theta: Math.PI * 0.8,
    phi: 0.72,
  },
  shock: {
    target: [6.56, 3.18, 4.02],
    distance: 7.6,
    theta: -Math.PI / 3,
    phi: 0.22,
  },
  "shock-dial": {
    target: [6.56, 3.18, 0.32],
    distance: 7.6,
    theta: (2 * Math.PI) / 3,
    phi: Math.PI - 0.22,
  },
  click: {
    target: [-9.57, 2.92, 2.65],
    distance: 14.8,
    theta: -1.8,
    phi: 0.75,
  },
  lid: { target: [-5.24, 4.72, 1.55], distance: 31, theta: 0.6, phi: 0.48 },
  guard: {
    target: [0.65, 0.42, 0.17],
    distance: 44,
    theta: (33.5 * Math.PI) / 180,
    phi: 0.06,
  },
  keyless: {
    target: [-8.0, -4.5, 0.28],
    distance: 38,
    theta: -0.9,
    phi: 2.55,
  },
  balance: {
    target: [6.561, 3.179, 2.15],
    distance: 7.4,
    theta: Math.PI / 2,
    phi: 1.48,
  },
  fork: {
    target: [4.722, 0.575, 1.48],
    distance: 5.8,
    theta: Math.PI / 2,
    phi: 1.46,
  },
  escape: {
    target: [3.08, -1.751, 1.45],
    distance: 6.4,
    theta: Math.PI / 2,
    phi: 1.44,
  },
  screw: {
    target: [7.465, 0.7, 1.5],
    distance: 5.8,
    theta: Math.PI / 2,
    phi: 1.44,
  },
};

// Seiko 7009A disassembly Z-offsets (mm at 100% explode): dial side negative, train side positive
const EXPLODE_Z = {
  "dial-holding-ring": -14.5,
  "day-disk-star": -12.0,
  "day-snap": -13,
  "day-return-springs": -6.1,
  "driver-screw": -5.3,
  "day-jumper": -10.4,
  "date-dial-guard": -9.0,
  "date-dial-guard-6106": -9.0,
  "guard-screws": -9.8,
  "date-dial": -7.6,
  "date-jumper": -6.6,
  "day-corrector": -5.6,
  "date-driving-wheel": -4.6,
  "intermediate-date": -3.8,
  "hour-wheel": -3.0,
  "minute-wheel": -2.4,
  "cannon-pinion": -1.8,
  "setting-lever-spring": -5.0,
  "setting-lever": -3.6,
  yoke: -2.6,
  "clutch-wheel": -1.6,
  "winding-stem": -1.6,
  "crown-cap": -1.6,
  "crown-gasket": -1.6,
  "eccentric-dial-pins": 0,
  "dial-feet": -16.2,
  "main-plate": 0.0,
  "upper-diashock-spring": 12.8,
  "lower-diashock-spring": -5.9,
  "center-wheel": 1.6,
  "barrel-complete": 2.4,
  "center-cock": 3.4,
  "center-screw": 4.2,
  "escape-wheel": 3.6,
  "third-wheel": 4.6,
  "fourth-wheel": 5.6,
  "pallet-fork": 4.4,
  "pallet-cock": 5.8,
  "pallet-screws": 7.0,
  "first-reduction-holder": 6.4,
  "train-bridge": 7.6,
  "train-screws": 9.0,
  "ratchet-wheel": 9.6,
  "crown-wheel": 9.6,
  "click-assembly": 10.2,
  "ratchet-screw": 11.2,
  "balance-complete": 8.4,
  "balance-cock": 10.8,
  "balance-screw": 12.2,
  "stud-screw": 12.2,
  "minute-wheel-bridge": -2.8,
  "date-corrector": -5.4,
  "second-setting-lever": 4.2,
  "transmission-wheel": 11.4,
  "pawl-lever": 11.8,
  "auto-holder": 12.8,
  "auto-framework": 14.0,
  "first-reduction": 10.6,
  // Citizen Cal. A710G Eco-Drive Solar Quartz exploded Z-offsets
  "a710-dial": -14.2,
  "a710-solar-cell": -11.6,
  "a710-date-guard": -9.4,
  "a710-date-dial": -7.8,
  "a710-hour-wheel": -6.2,
  "a710-calendar-wheels": -4.8,
  "a710-dual-time": -3.6,
  "a710-minute-train": -2.4,
  "a710-cannon-pinion": -1.4,
  "a710-plate": 0.0,
  "a710-stem-clutch": -1.6,
  "a710-keyless-levers": 1.8,
  "a710-keyless-springs": 3.0,
  "a710-stator": 2.4,
  "a710-rotor": 3.4,
  "a710-fifth": 4.2,
  "a710-fourth": 5.0,
  "a710-third": 4.6,
  "a710-train-bridge": 6.4,
  "a710-coil-unit": 7.6,
  "a710-plate-supporter": 8.8,
  "a710-circuit-unit": 10.2,
  "a710-circuit-supporter": 11.8,
  "a710-battery": 13.6,
  // Seiko Cal. 8F56A High-Accuracy 196 kHz Perpetual Calendar GMT exploded Z-offsets
  "s8f56-dial": -15.0,
  "s8f56-dial-ring": -13.2,
  "s8f56-date-guard": -11.4,
  "s8f56-24h-clutch": -10.0,
  "s8f56-date-dial": -8.8,
  "s8f56-hour-wheel": -7.4,
  "s8f56-gmt-inter": -6.2,
  "s8f56-date-jumper": -5.0,
  "s8f56-cal-plate": -3.8,
  "s8f56-hour-correctors": -2.6,
  "s8f56-ultra-rotor": -1.6,
  "s8f56-24h-wheel": -1.2,
  "s8f56-plate": 0.0,
  "s8f56-ultra-stator": 1.6,
  "s8f56-center": 2.2,
  "s8f56-stem-clutch": -1.4,
  "s8f56-keyless": 3.0,
  "s8f56-stator": 3.8,
  "s8f56-rotor": 4.6,
  "s8f56-fifth": 5.2,
  "s8f56-third": 5.8,
  "s8f56-fourth": 6.4,
  "s8f56-train-bridge": 7.6,
  "s8f56-coil": 8.8,
  "s8f56-circuit": 10.4,
  "s8f56-circuit-cover": 12.2,
  "s8f56-battery": 14.4,
  "magic-lever": 11.8,
  "second-reduction": 12.6,
  "second-reduction-screw": 13.8,
  "oscillating-weight": 15.8,
};

// Flat plates mirror a whole patch of sky, so any hard-edged light in it shows
// up as stripes. Broad lobes keep every reflection a continuous gradient.
function studio(renderer) {
  const sky = new T.Mesh(
    new T.SphereGeometry(10, 64, 32),
    new T.ShaderMaterial({
      side: T.BackSide,
      vertexShader:
        "varying vec3 d; void main(){d=position; gl_Position=projectionMatrix*modelViewMatrix*vec4(position,1.);}",
      fragmentShader: `
        varying vec3 d;
        float lobe(vec3 at,float width){return exp((dot(normalize(d),normalize(at))-1.)*width);}
        void main(){
          float lift=abs(normalize(d).z);
          vec3 c=mix(vec3(.13,.13,.135),vec3(.56,.55,.545),lift*lift);
          c+=vec3(2.1,2.02,1.9)*lobe(vec3(.5,.75,.9),7.);
          c+=vec3(.72,.76,.84)*lobe(vec3(-.9,-.3,.5),6.);
          c+=vec3(1.5,1.52,1.6)*lobe(vec3(-.5,-.5,-.9),6.);
          gl_FragColor=vec4(c,1.);
        }`,
    }),
  );
  const generator = new T.PMREMGenerator(renderer);
  const map = generator.fromScene(new T.Scene().add(sky), 0.02);
  generator.dispose();
  sky.geometry.dispose();
  sky.material.dispose();
  return map;
}

export class CadStage extends HTMLElement {
  constructor() {
    super();
    this.renderer = new T.WebGLRenderer({ alpha: true, antialias: true });
    this.renderer.localClippingEnabled = true;
    this.renderer.toneMapping = T.NeutralToneMapping;
    this.scene = new T.Scene();
    // Metal is only as bright as what it reflects.
    this.reflections = studio(this.renderer);
    this.scene.environment = this.reflections.texture;
    this.scene.environmentIntensity = 0.74;
    this.camera = new T.PerspectiveCamera(34, 1, 0.05, 400);

    this.root = new T.Group();
    this.scene.add(this.root);

    this.interferenceGroup = new T.Group();
    this.scene.add(this.interferenceGroup);

    this.partMeshes = new Map();
    this.clipPlane = new T.Plane(new T.Vector3(0, 0, -1), 100);
    this.clippingEnabled = false;

    const key = new T.DirectionalLight(0xfff5e6, 1.15);
    key.position.set(22, 26, 38);
    const fill = new T.DirectionalLight(0xd9dfe8, 0.5);
    fill.position.set(-28, -18, 22);
    const rim = new T.DirectionalLight(0xffd79d, 0.75);
    rim.position.set(4, -30, -16);
    const dialKey = new T.DirectionalLight(0xf3f6fc, 1.3);
    dialKey.position.set(-16, -14, -34);
    this.scene.add(key, fill, rim, dialKey, new T.AmbientLight(0xd8dfe9, 0.2));

    const guideGeo = new T.RingGeometry(15.2, 15.45, 64);
    const guideMat = new T.MeshBasicMaterial({
      color: 0xedbf72,
      side: T.DoubleSide,
      transparent: true,
      opacity: 0.25,
    });
    this.sectionGuide = new T.Mesh(guideGeo, guideMat);
    this.sectionGuide.visible = false;
    this.scene.add(this.sectionGuide);

    this.target = new T.Vector3();
    this.aim("full");
    this.lastFocus = "full";
    this.lastAssemblyKey = "";
    this.lastExportToken = 0;
    this.jobId = 0;
    this.exportId = 0;
    this.pointers = new Map();
    this.drag = null;
    this.viewState = null;
  }

  aim(focus) {
    const preset = FOCUS_PRESETS[focus] ?? FOCUS_PRESETS.full;
    this.target.set(...preset.target);
    this.distance = preset.distance;
    this.theta = preset.theta;
    this.phi = preset.phi;
  }

  connectedCallback() {
    this.append(this.renderer.domElement);
    this.worker = new Worker(new URL("./cad-worker.js", import.meta.url), {
      type: "module",
    });
    this.worker.onmessage = this.onWorkerMessage;

    this.observer = new ResizeObserver(() => {
      const w = Math.max(1, this.clientWidth);
      const h = Math.max(1, this.clientHeight);
      this.renderer.setPixelRatio(Math.min(2, devicePixelRatio));
      this.renderer.setSize(w, h);
      this.camera.aspect = w / h;
      this.camera.updateProjectionMatrix();
      this.updateCamera();
    });
    this.observer.observe(this);

    this.addEventListener("pointerdown", this.onDown);
    this.addEventListener("pointermove", this.onMove);
    this.addEventListener("pointerup", this.onUp);
    this.addEventListener("pointercancel", this.onUp);
    this.addEventListener("wheel", this.onWheel, { passive: false });
    this.addEventListener("contextmenu", this.onContext);

    if (this.pendingAssembly) {
      this.runVerify(
        this.pendingAssembly.key,
        this.pendingAssembly.payload,
        this.pendingAssembly.bundle,
      );
      this.pendingAssembly = null;
    }
    this.updateCamera();
  }

  disconnectedCallback() {
    this.observer?.disconnect();
    this.worker?.terminate();
    this.worker = null;
    this.clearMeshes();
    this.reflections.dispose();
    this.renderer.dispose();
  }

  clearMeshes() {
    for (const g of [this.root, this.interferenceGroup]) {
      g.traverse((o) => {
        o.geometry?.dispose();
        o.material?.dispose();
      });
      g.clear();
    }
    this.partMeshes.clear();
  }

  set assembly(value) {
    if (!value) return;
    const bundle = value.bundle || "./cad-nominal";
    const key = (value.key || JSON.stringify(value.payload)) + "|" + bundle;
    if (key === this.lastAssemblyKey) return;
    this.lastAssemblyKey = key;
    this.currentPayload = value.payload;
    this.returns = returnRig(value.payload.parts);
    const clickPart = value.payload.parts.find(
      (p) => p.id === "click-assembly",
    );
    const ratchetPart = value.payload.parts.find(
      (p) => p.id === "ratchet-wheel",
    );
    this.cycle =
      clickPart && ratchetPart ? ratchetCycle(clickPart, ratchetPart) : null;
    if (this.worker) this.runVerify(value.key, value.payload, bundle);
    else
      this.pendingAssembly = { key: value.key, payload: value.payload, bundle };
  }

  async runVerify(key, payload, bundle = "./cad-nominal") {
    const id = ++this.jobId;
    if (key === nominalKey) {
      try {
        const baked = await loadNominal(payload, bundle);
        if (id !== this.jobId) return;
        this.rebuildMeshes(baked.meshes, []);
        this.dispatchEvent(
          baked.report
            ? new CustomEvent("cad-report", { detail: baked.report })
            : new CustomEvent("cad-preview"),
        );
        this.applyView();
      } catch (error) {
        if (id === this.jobId) {
          this.clearMeshes();
          this.renderNow();
          this.dispatchEvent(
            new CustomEvent("cad-error", {
              detail: error.message + ". Run npm run elm and reload.",
            }),
          );
        }
      }
      return;
    }
    if (id !== this.jobId) return;
    this.worker.postMessage({ type: "verify", id, key, assembly: payload });
  }

  set exportToken(token) {
    if (!token || token === this.lastExportToken) return;
    this.lastExportToken = token;
    if (this.worker) {
      this.worker.postMessage({
        type: "export-step",
        id: ++this.exportId,
        key: this.lastAssemblyKey,
        assembly: this.currentPayload,
        drive: this.viewState?.drive,
      });
    }
  }

  set view(v) {
    if (!v) return;
    this.viewState = v;
    if (v.focus && v.focus !== this.lastFocus) {
      this.lastFocus = v.focus;
      this.aim(v.focus);
      this.updateCamera();
    }
    if (v.cameraCommand && v.cameraCommand !== this.lastCamCmd) {
      this.lastCamCmd = v.cameraCommand;
      const cmd = v.cameraCommand.split(":")[0];
      if (cmd === "in") this.distance = Math.max(1.8, this.distance * 0.78);
      else if (cmd === "out")
        this.distance = Math.min(80, this.distance * 1.28);
      else if (cmd === "reset") this.aim(v.focus);
      this.updateCamera();
    }
    this.applyView();
  }

  // Verification and export are numbered separately, so a late reply for
  // either never lands on a newer request.
  onWorkerMessage = (event) => {
    const msg = event.data;
    const current =
      msg.job === "export" ? msg.id === this.exportId : msg.id === this.jobId;
    if (!current) return;
    if (msg.type === "verified") {
      this.rebuildMeshes(msg.meshes, msg.interferenceMeshes);
      this.dispatchEvent(new CustomEvent("cad-report", { detail: msg.report }));
      this.applyView();
    } else if (msg.type === "step") {
      const blob = new Blob([msg.step], { type: "application/step" });
      const url = URL.createObjectURL(blob);
      const link = document.createElement("a");
      link.href = url;
      link.download = "seiko-7009a-caliber.step";
      link.click();
      setTimeout(() => URL.revokeObjectURL(url), 4000);
    } else if (msg.type === "error") {
      this.dispatchEvent(
        new CustomEvent(
          msg.job === "export" ? "cad-export-error" : "cad-error",
          { detail: msg.message },
        ),
      );
    }
  };

  makeMaterial(id, piece) {
    const { color, finish } = metal(id, piece);
    const rubber = id === "crown-gasket";
    const isMatte = rubber || finish === 9;
    const isPcb = finish === 36;
    const isPcbTrace = finish === 38;
    const isSolar = finish === 37;
    const isRuby = finish === 11 || finish === 30;
    const isBlued = piece.color === 0x3d5e96;
    const isGold = finish === 20 || finish === 21 || color === 0xf2b853;
    const mat = new T.MeshStandardMaterial({
      color,
      metalness: isMatte
        ? 0.04
        : isPcb
          ? 0.14
          : isPcbTrace
            ? 0.45
            : isSolar
              ? 0.25
              : isRuby
                ? 0.12
                : isGold
                  ? 0.84
                  : id === "main-plate" || id.endsWith("-plate")
                    ? 0.85
                    : 0.88,
      roughness: isMatte
        ? 0.78
        : isPcb
          ? 0.44
          : isPcbTrace
            ? 0.34
            : isSolar
              ? 0.18
              : isRuby
                ? 0.14
                : isBlued
                  ? 0.2
                  : 0.3,
      emissive: isRuby ? 0x660b33 : 0x000000,
      emissiveIntensity: isRuby ? 0.18 : 0,
      side: T.DoubleSide,
      transparent: false,
      opacity: 1,
      clippingPlanes: [],
      dithering: true,
    });
    if (finish === 17 || finish === 18) {
      mat.roughness = 0.18;
      mat.metalness = 0.9;
    }
    const cover = finish === 12;
    if (cover) {
      mat.transparent = true;
      mat.depthWrite = false;
      mat.side = T.FrontSide;
      mat.opacity = 0.26;
      mat.metalness = 0.2;
    }
    mat.userData = { isRuby, cover };
    return mat;
  }

  rebuildMeshes(meshes, interferenceMeshes) {
    this.clearMeshes();
    for (const [id, data] of Object.entries(meshes)) {
      const pivot = new T.Group();
      pivot.position.set(data.pivotX, data.pivotY, 0);
      const mats = [];
      for (const sm of data.submeshes ?? [data]) {
        const geo = cadGeometry(sm, deforms(id, sm.role));
        const mat = this.makeMaterial(id, sm);
        const stamp = imprint(id, geo, this.currentPayload);
        if (stamp) {
          mat.map = stamp;
          mat.bumpMap = stamp;
          mat.bumpScale = 0.022;
        }
        mats.push(mat);
        const milled =
          !sm.role?.startsWith("regulator-") &&
          [
            "main-plate",
            "balance-cock",
            "train-bridge",
            "center-cock",
            "pallet-cock",
          ].includes(id) &&
          [0xa7acb5, 0x99a1ae, 0xa1a8b4, 0x9aa3b0, 0x8f96a2].includes(sm.color);
        if (milled) {
          mat.metalness = 0.82;
          mat.roughness = 0.33;
          mat.color.setHex(0xe6e8ea);
          const shade = new Float32Array(sm.positions.length);
          const normals = geo.getAttribute("normal");
          for (let i = 0; i < normals.count; ++i) {
            const nz = normals.getZ(i);
            const z = sm.positions[3 * i + 2];
            const depth =
              id === "main-plate" ? Math.max(0, nz > 0 ? 1 - z : z - 0.1) : 0;
            shade.fill(
              (0.62 + 0.38 * Math.abs(nz)) / (1 + 1.35 * depth),
              3 * i,
              3 * i + 3,
            );
          }
          geo.setAttribute("color", new T.BufferAttribute(shade, 3));
          mat.vertexColors = true;
        }
        const mesh = new T.Mesh(geo, mat);
        mesh.position.set(-data.pivotX, -data.pivotY, 0);
        mesh.userData = { id, cadId: id, role: sm.role };
        if (sm.role?.startsWith("dial-cam-")) {
          const [x, y] = this.currentPayload.parts
            .find((part) => part.id === id)
            .datums.find(
              (d) => d.name === sm.role.replace("dial-cam", "mount"),
            ).origin;
          mesh.userData.pin = new T.Vector3(x, y, 0);
        }
        if (milled) {
          const edgeMat = new T.LineBasicMaterial({
            color: 0x534635,
            depthWrite: false,
            transparent: true,
            opacity: 0.44,
          });
          const edges = new T.LineSegments(
            new T.EdgesGeometry(geo, 35),
            edgeMat,
          );
          edges.raycast = () => {};
          mesh.add(edges);
          mesh.userData.edges = edges;
        }
        pivot.add(mesh);
      }

      this.root.add(pivot);
      this.partMeshes.set(id, { pivot, mats, origin: pivot.position.clone() });
    }

    for (const im of interferenceMeshes) {
      const geo = new T.BufferGeometry();
      geo.setAttribute("position", new T.BufferAttribute(im.positions, 3));
      geo.setIndex(new T.BufferAttribute(im.indices, 1));
      geo.computeVertexNormals();
      const mat = new T.MeshStandardMaterial({
        color: 0xff2b4a,
        emissive: 0xcc1130,
        emissiveIntensity: 0.75,
        roughness: 0.25,
        metalness: 0.1,
        side: T.DoubleSide,
        depthTest: false,
        transparent: true,
        opacity: 0.85,
      });
      const mesh = new T.Mesh(geo, mat);
      mesh.renderOrder = 20;
      mesh.userData = { partA: im.partA, partB: im.partB };
      this.interferenceGroup.add(mesh);
    }
    this.renderNow();
  }

  applyView() {
    const v = this.viewState;
    if (!v) return;

    // Cross-section clipping plane in real mm
    const axis = v.sectionAxis || "off";
    const pos = v.sectionPosMm ?? 0;
    this.clippingEnabled = axis !== "off";
    if (axis === "x") {
      this.clipPlane.set(new T.Vector3(-1, 0, 0), pos);
      this.sectionGuide.position.set(pos, 1.0, 2.0);
      this.sectionGuide.rotation.set(0, Math.PI / 2, 0);
    } else if (axis === "y") {
      this.clipPlane.set(new T.Vector3(0, -1, 0), pos);
      this.sectionGuide.position.set(5.0, pos, 2.0);
      this.sectionGuide.rotation.set(Math.PI / 2, 0, 0);
    } else if (axis === "z") {
      this.clipPlane.set(new T.Vector3(0, 0, -1), pos);
      this.sectionGuide.position.set(5.0, 1.0, pos);
      this.sectionGuide.rotation.set(0, 0, 0);
    }
    this.sectionGuide.visible = this.clippingEnabled;

    const planes = this.clippingEnabled ? [this.clipPlane] : [];
    const isolated = v.isolated ? new Set(v.isolated.split(",")) : null;
    const selected = v.selected || "";
    const transparent = Boolean(v.transparent);
    const progress = Number(v.explode || 0);
    const keeper =
      v.focus === "shock"
        ? "upper-diashock-spring"
        : v.focus === "shock-dial"
          ? "lower-diashock-spring"
          : "";
    const click = v.focus === "click";
    const explode = keeper || click || v.focus === "dial-feet" ? 0 : progress;
    const wind = this.cycle?.at(click ? progress : 0);

    for (const [id, entry] of this.partMeshes.entries()) {
      entry.pivot.visible = !isolated || isolated.has(id);
      const joint = v.drive?.motions[id];
      entry.pivot.position.copy(entry.origin);
      entry.pivot.position.z = (EXPLODE_Z[id] || 0) * explode;
      if (id === "dial-feet") entry.pivot.position.z -= v.dialMount.travel;
      const isSelected = id === selected;
      for (const mesh of entry.pivot.children) {
        deformPiece(
          mesh,
          entry.origin,
          v.drive?.motions,
          this.returns,
          v.springPack,
        );
        const pin = mesh.userData.pin;
        if (pin) {
          mesh.rotation.z = v.dialMount.turn;
          mesh.position
            .copy(pin)
            .applyQuaternion(mesh.quaternion)
            .negate()
            .add(pin);
        }
        const edges = mesh.userData.edges;
        if (edges) {
          edges.visible = !transparent || isSelected;
          edges.material.clippingPlanes = planes;
        }
      }
      for (const mat of entry.mats) {
        mat.clippingPlanes = planes;
        const see = mat.userData.cover || (transparent && !isSelected);
        // Transparency switches the shader's OPAQUE define; nothing else here does.
        if (mat.transparent !== see) {
          mat.transparent = see;
          mat.depthWrite = !see;
          mat.needsUpdate = true;
        }
        mat.opacity = mat.userData.cover ? 0.26 : see ? 0.28 : 1.0;
        if (id === "crown-cap" && v.crownFlash > 0) {
          mat.emissive.setHex(0xe0e6ed);
          mat.emissiveIntensity = 0.35 * v.crownFlash;
        } else if (isSelected) {
          mat.emissive.setHex(0x6b4714);
          mat.emissiveIntensity = 0.45;
        } else if (mat.userData?.isRuby) {
          mat.emissive.setHex(0x660b33);
          mat.emissiveIntensity = 0.18;
        } else {
          mat.emissive.setHex(0x000000);
          mat.emissiveIntensity = 0;
        }
      }

      // Apply exact dynamic pose rotation around part arbor
      if (id === "yoke") entry.pivot.rotation.z = 0;
      else if (joint) {
        poseJoint(
          entry.pivot,
          entry.origin,
          joint,
          (EXPLODE_Z[id] || 0) * explode,
        );
      } else if (v.pose) {
        if (id === "escape-wheel") entry.pivot.rotation.z = v.pose.escapeRad;
        else if (id === "pallet-fork") entry.pivot.rotation.z = v.pose.forkRad;
        else if (id === "balance-complete")
          entry.pivot.rotation.z = v.pose.balanceRad;
        else entry.pivot.rotation.z = 0;
        if (id === "balance-complete") {
          for (const m of entry.pivot.children) {
            if (!["hairspring", "stud"].includes(m.userData.role)) continue;
            m.quaternion.copy(entry.pivot.quaternion).invert();
            m.position
              .copy(entry.origin)
              .negate()
              .applyQuaternion(m.quaternion);
            if (m.userData.role === "hairspring")
              flex(m, entry.origin, v.pose.balanceRad);
          }
        }
      }
    }

    for (const id of ["upper-diashock-spring", "lower-diashock-spring"]) {
      const entry = this.partMeshes.get(id);
      if (!entry) continue;
      const direction = id.startsWith("upper") ? 1 : -1;
      const amount = keeper === id ? progress : 0;
      releaseKeeper(entry.pivot, amount, entry.origin, Math.PI / 6, direction);
      entry.pivot.position.z += direction * Math.max(0, amount - 0.6) * 2;
    }
    const blade = this.partMeshes.get("click-assembly");
    if (blade) {
      const { angle, length } = clickBlade(
        this.currentPayload.parts,
        blade.origin,
      );
      bendClick(
        blade.pivot.children[0],
        wind.lift,
        blade.origin,
        angle,
        length,
      );
      if (click)
        for (const name of ["ratchet-wheel", "ratchet-screw"])
          this.partMeshes.get(name).pivot.rotation.z = wind.wheel;
    }
    this.renderNow();
  }

  // The presets frame a landscape stage; back off to fit a narrow one.
  get range() {
    return this.distance * Math.max(1, 1.15 / this.camera.aspect);
  }

  updateCamera() {
    const sinPhi = Math.sin(this.phi);
    const range = this.range;
    this.camera.position.set(
      this.target.x + range * sinPhi * Math.cos(this.theta),
      this.target.y + range * sinPhi * Math.sin(this.theta),
      this.target.z + range * Math.cos(this.phi),
    );
    this.camera.up.set(0, 0, 1);
    this.camera.lookAt(this.target);
    this.renderNow();
  }

  renderNow() {
    if (!this.clientWidth || !this.clientHeight) return;
    this.renderer.render(this.scene, this.camera);
  }

  onContext = (e) => e.preventDefault();

  onWheel = (e) => {
    e.preventDefault();
    this.distance = Math.min(
      85,
      Math.max(1.4, this.distance * Math.exp(e.deltaY * 0.0014)),
    );
    this.updateCamera();
  };

  pickAt(e) {
    const rect = this.getBoundingClientRect();
    const ray = new T.Raycaster();
    ray.setFromCamera(
      {
        x: ((e.clientX - rect.left) * 2) / rect.width - 1,
        y: 1 - ((e.clientY - rect.top) * 2) / rect.height,
      },
      this.camera,
    );
    const meshes = [...this.partMeshes.values()]
      .filter((entry) => entry.pivot.visible)
      .flatMap((entry) => entry.pivot.children);
    return ray.intersectObjects(meshes, false)[0]?.object.userData.id;
  }

  operate(detail) {
    this.dispatchEvent(new CustomEvent("cad-crown", { detail }));
  }

  pan(dx, dy) {
    const right = new T.Vector3();
    const up = new T.Vector3();
    this.camera.matrixWorld.extractBasis(right, up, new T.Vector3());
    const scale = this.range * 0.0013;
    this.target.addScaledVector(right, -dx * scale);
    this.target.addScaledVector(up, dy * scale);
  }

  grip() {
    const [a, b] = this.pointers.values();
    return {
      x: (a.x + b.x) / 2,
      y: (a.y + b.y) / 2,
      spread: Math.max(1, Math.hypot(a.x - b.x, a.y - b.y)),
    };
  }

  onDown = (e) => {
    this.setPointerCapture(e.pointerId);
    this.pointers.set(e.pointerId, { x: e.clientX, y: e.clientY });
    if (this.pointers.size > 1) {
      if (!this.drag?.axis) this.drag = null;
      return;
    }
    this.drag = {
      sx: e.clientX,
      sy: e.clientY,
      x: e.clientX,
      y: e.clientY,
      pan: e.button === 2 || e.shiftKey,
    };
    const joint = this.viewState?.drive?.motions["winding-stem"];
    if (
      joint &&
      !this.drag.pan &&
      ["winding-stem", "crown-cap", "crown-gasket"].includes(this.pickAt(e))
    ) {
      const p = this.partMeshes.get("winding-stem").pivot.position;
      const vec = p
        .clone()
        .add(new T.Vector3(...joint.axis))
        .project(this.camera)
        .sub(p.clone().project(this.camera));
      this.drag.axis = new T.Vector2(
        vec.x * this.clientWidth,
        -vec.y * this.clientHeight,
      ).normalize();
    }
  };

  onMove = (e) => {
    if (!this.pointers.has(e.pointerId)) return;
    if (this.pointers.size > 1 && !this.drag) {
      const before = this.grip();
      this.pointers.set(e.pointerId, { x: e.clientX, y: e.clientY });
      const after = this.grip();
      this.distance = Math.min(
        85,
        Math.max(1.4, (this.distance * before.spread) / after.spread),
      );
      this.pan(after.x - before.x, after.y - before.y);
      this.updateCamera();
      return;
    }
    if (!this.drag) return;
    const dx = e.clientX - this.drag.x;
    const dy = e.clientY - this.drag.y;
    this.drag.x = e.clientX;
    this.drag.y = e.clientY;
    if (this.drag.axis) {
      const { axis, sx, sy } = this.drag;
      const along = (e.clientX - sx) * axis.x + (e.clientY - sy) * axis.y;
      const across = (e.clientY - sy) * axis.x - (e.clientX - sx) * axis.y;
      this.operate({ along, across });
      return;
    }
    if (this.drag.pan) {
      this.pan(dx, dy);
    } else {
      this.theta -= dx * 0.008;
      this.phi = Math.min(
        Math.PI - 0.06,
        Math.max(0.06, this.phi - dy * 0.008),
      );
    }
    this.updateCamera();
  };

  onUp = (e) => {
    if (
      this.drag?.axis &&
      e.type === "pointerup" &&
      (this.drag.x !== e.clientX || this.drag.y !== e.clientY)
    )
      this.onMove(e);
    this.pointers.delete(e.pointerId);
    const tap =
      this.drag &&
      e.type === "pointerup" &&
      !this.drag.pan &&
      Math.hypot(this.drag.sx - e.clientX, this.drag.sy - e.clientY) < 4;
    if (this.drag?.axis) this.operate({ tap });
    else if (tap)
      this.dispatchEvent(
        new CustomEvent("cad-pick", { detail: this.pickAt(e) || "" }),
      );
    this.drag = null;
  };
}
