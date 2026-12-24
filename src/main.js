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
import "./photo-overlay";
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
} from "lucide";
import { AudioPad } from "./audio";
customElements.define("audio-pad", AudioPad);
import { Stage } from "./stage";
const icons = {
  Blend,
  Boxes,
  CircleDot,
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
Promise.allSettled([
  document.fonts.load('500 87px "Jost Variable"'),
  document.fonts.load('640 92px "Noto Sans Display Variable"'),
]).then(() => {
  const currentTab = () =>
    new URL(location.href).searchParams.get("tab") ?? "dial";
  const app = window.Elm.Main.init({
    node: document.querySelector("#app"),
    flags: currentTab(),
  });
  app.ports.pushTab.subscribe((tab) => {
    const url = new URL(location.href);
    url.searchParams.set("tab", tab);
    history.pushState(null, "", url);
  });
  window.addEventListener("popstate", () =>
    app.ports.popTab.send(currentTab()),
  );
});
