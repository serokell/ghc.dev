import { mount } from "svelte";
import App from "./App.svelte";
import { decode } from "./lib/permalink";

const shared = await decode(location.hash.slice(1));
// The state is the page's from now on: reloading shouldn't open the link
// again over the edits made since.
if (shared) history.replaceState(null, "", location.pathname + location.search);

// Opening another link in this tab only changes the fragment.
addEventListener("hashchange", () => location.reload());

// The app takes the place of the page shown while it downloaded.
document.getElementById("loading")?.remove();
mount(App, {
  target: document.getElementById("app")!,
  props: {
    shared: shared instanceof Error ? null : shared,
    linkError: shared instanceof Error ? shared.message : null,
  },
});
