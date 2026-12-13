// The answer is where one types: it has the keyboard as soon as it is there, and Ctrl+Enter (or Cmd+Enter) sends it.
document.addEventListener("DOMContentLoaded", () => {
  $(document).on("shiny:value", (event) => {
    if (event.target.id !== "interview") return;
    setTimeout(() => {
      const box = document.querySelector("#interview textarea[data-send]");
      // Not when it is in another tab, under a dialog, or when one is typing elsewhere.
      if (!box || box.offsetParent === null || document.querySelector(".modal.show, dialog[open]")) return;
      const active = document.activeElement;
      if (active && active !== box && active.matches("input, textarea, select")) return;
      box.focus({ preventScroll: true });
      box.setSelectionRange(box.value.length, box.value.length);
    }, 0);
  });
});
document.addEventListener("keydown", (event) => {
  const button = event.key === "Enter" && (event.ctrlKey || event.metaKey) && event.target.dataset?.send;
  if (!button) return;
  event.preventDefault();
  // Leaving the box makes Shiny send what is in it at once, before the click.
  event.target.blur();
  document.getElementById(button)?.click();
});
