import { boot } from "./runtime/boot.js";
import { mount } from "./runtime/gfx.js";

const instance = await boot({ wasm: new URL("./PlanEditor.wasm", import.meta.url), entry: "start" });
if (instance) {
  mount(instance, "gfx");
  document.getElementById("status-banner").hidden = true;      // the status is for errors; a loaded editor needs no banner
  document.getElementById("gfx").focus();
}
