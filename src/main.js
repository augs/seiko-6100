import "@fontsource-variable/jost";
import "@fontsource-variable/noto-sans-display";
import "@fontsource/ibm-plex-mono/400.css";
import "./style.css";
import "./manual.css";
import "./inspection.css";
import "./bench.css";
import "./dynamics.css";
import "./crown.css";
import "./scope.css";
import "./exploded.css";
import "./compare.css";
import "./inspection-cad.css";
import "./overlay.css";
import "./chrome.css";
import {
  createElement,
  Blend,
  Boxes,
  Orbit,
  Disc3,
  Cog,
  GitFork,
  Aperture,
  Layers,
  CalendarDays,
  SlidersHorizontal,
  Clock3,
  EyeOff,
  Eye,
  RotateCcw,
  RotateCw,
  X,
  Scan,
  BookOpen,
  Info,
  Pause,
  Play,
  StepForward,
  Menu,
  Upload,
  Box,
  Plus,
  Minus,
  FlipVertical2,
  Minimize,
  Maximize,
  Move3d,
  Mouse,
  Volume2,
  VolumeX,
  Watch,
  CircleDot,
  ClipboardCheck,
} from "lucide";
import { AudioPad } from "./audio";
customElements.define("audio-pad", AudioPad);
import { Stage } from "./stage";
const icons = {
  Blend,
  Boxes,
  CircleDot,
  ClipboardCheck,
  Orbit,
  Disc3,
  Cog,
  GitFork,
  Aperture,
  Layers,
  CalendarDays,
  SlidersHorizontal,
  Clock3,
  EyeOff,
  Eye,
  RotateCcw,
  RotateCw,
  X,
  Scan,
  BookOpen,
  Info,
  Pause,
  Play,
  StepForward,
  Menu,
  Upload,
  Box,
  Plus,
  Minus,
  FlipVertical2,
  Minimize,
  Maximize,
  Move3d,
  Mouse,
  Volume2,
  VolumeX,
  Watch,
  // Two wheels in mesh, drawn on Lucide's 24-unit grid.
  GearPair: [
    ["circle", { cx: 8.5, cy: 12, r: 6.5 }],
    ["circle", { cx: 18.5, cy: 12, r: 3.5 }],
  ],
};
customElements.define(
  "ui-icon",
  class extends HTMLElement {
    static observedAttributes = ["name"];
    attributeChangedCallback(_, old, n) {
      this.replaceChildren(createElement(icons[n]));
    }
  },
);
customElements.define("watch-stage", Stage);
import { PdfPage } from "./pdf";
import { CadStage } from "./cad-stage";
customElements.define("pdf-page", PdfPage);
customElements.define("cad-stage", CadStage);
const CHECKLIST_KEY = "seiko-6100-reassembly-checklist";
const DISASSEMBLY_KEY = "seiko-6100-disassembly-checklist";
function loadList(key) {
  try {
    const raw = localStorage.getItem(key);
    const parsed = raw ? JSON.parse(raw) : [];
    return Array.isArray(parsed)
      ? parsed.filter((n) => Number.isInteger(n))
      : [];
  } catch {
    return [];
  }
}
function saveList(key, items) {
  try {
    localStorage.setItem(key, JSON.stringify(items));
  } catch {
    // Ignore storage quota or private-mode errors.
  }
}
Promise.allSettled([
  document.fonts.load('500 87px "Jost Variable"'),
  document.fonts.load('640 92px "Noto Sans Display Variable"'),
]).then(() => {
  const currentTab = () =>
    new URL(location.href).searchParams.get("tab") ?? "dial";
  const app = window.Elm.Main.init({
    node: document.querySelector("#app"),
    flags: {
      tab: currentTab(),
      checklist: loadList(CHECKLIST_KEY),
      disassemblyChecklist: loadList(DISASSEMBLY_KEY),
    },
  });
  app.ports.pushTab.subscribe((tab) => {
    const url = new URL(location.href);
    url.searchParams.set("tab", tab);
    history.pushState(null, "", url);
  });
  app.ports.saveChecklist.subscribe((items) => saveList(CHECKLIST_KEY, items));
  app.ports.saveDisassemblyChecklist.subscribe((items) =>
    saveList(DISASSEMBLY_KEY, items),
  );
  window.addEventListener("popstate", () =>
    app.ports.popTab.send(currentTab()),
  );
});
