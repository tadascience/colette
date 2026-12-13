// Going to another journal loads the page again. What was just typed may still be on its way: ask the application first. It
// answers after it has read everything sent before, and only then is the page left.
document.addEventListener("click", (event) => {
  const link = event.target.closest("a[data-journal]");
  if (!link || event.metaKey || event.ctrlKey || event.shiftKey || !window.Shiny?.shinyapp?.isConnected()) return;
  event.preventDefault();
  Shiny.setInputValue("leave_for", link.getAttribute("href"), { priority: "event" });
});
document.addEventListener("DOMContentLoaded", () => {
  Shiny.addCustomMessageHandler("colette-go", (search) => { window.location.search = search; });
});
