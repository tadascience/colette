// Moves through the steps written in R/tour.R. The dialog is the browser's own: it keeps the keyboard inside, and Escape closes it.
document.addEventListener("DOMContentLoaded", () => {
  const tour = document.getElementById("tour");
  const card = tour.querySelector(".tour-card");
  const spot = tour.querySelector(".spot");
  const steps = [...tour.querySelectorAll(".step")];
  const button = (move) => tour.querySelector(`[data-move="${move}"]`);
  const tab = (name) => document.querySelector(`#tab [data-value="${name}"]`);
  let now = 0, before = null;

  // Around what an element holds: a Shiny output has no box of its own.
  const around = (element) => {
    const own = element.getBoundingClientRect();
    if (own.width > 0) return own;
    const range = document.createRange();
    range.selectNodeContents(element);
    return range.getBoundingClientRect();
  };

  const place = () => {
    const at = steps[now].dataset.at && document.querySelector(steps[now].dataset.at);
    const box = at && around(at);
    const width = window.innerWidth, height = window.innerHeight, gap = 14;
    const seen = box && box.width > 0 && box.height > 0 && box.right > 0 && box.left < width && box.bottom > 0 && box.top < height;
    tour.classList.toggle("centred", !seen);
    if (!seen) { card.style.left = card.style.top = ""; return; }
    Object.assign(spot.style, {
      left: `${box.left - 6}px`, top: `${box.top - 6}px`, width: `${box.width + 12}px`, height: `${box.height + 12}px`
    });
    // Under what it points at, or beside it, or above.
    const size = card.getBoundingClientRect();
    let left = box.left, top = box.bottom + gap;
    if (top + size.height > height) {
      if (box.right + gap + size.width < width) { left = box.right + gap; top = box.top; }
      else top = box.top - gap - size.height;
    }
    card.style.left = `${Math.max(gap, Math.min(left, width - size.width - gap))}px`;
    card.style.top = `${Math.max(gap, Math.min(top, height - size.height - gap))}px`;
  };

  const show = (step) => {
    now = step;
    steps.forEach((s, i) => { s.hidden = i !== now; });
    tour.setAttribute("aria-labelledby", `tour_title_${now + 1}`);
    if (steps[now].dataset.tab) tab(steps[now].dataset.tab)?.click();
    const last = now === steps.length - 1;
    button("-1").hidden = now === 0;
    button("end").classList.toggle("invisible", last);
    button("1").textContent = now === 0 ? "Show me" : last ? "Done" : "Next";
    place();
    button("1").focus();
  };

  const start = () => {
    if (tour.open) return;
    before = document.querySelector("#tab .nav-link.active")?.dataset.value;
    tour.showModal();
    show(0);
  };

  tour.addEventListener("click", (event) => {
    const move = event.target.dataset.move;
    if (!move) return;
    if (move === "end" || now + Number(move) >= steps.length) tour.close();
    else show(now + Number(move));
  });
  tour.addEventListener("keydown", (event) => {
    if (event.key === "ArrowRight" && now < steps.length - 1) show(now + 1);
    if (event.key === "ArrowLeft" && now > 0) show(now - 1);
  });
  // However it ends, the person is back where they were.
  tour.addEventListener("close", () => {
    if (before) tab(before)?.click();
    Shiny.setInputValue("toured", true, { priority: "event" });
  });
  window.addEventListener("resize", () => { if (tour.open) place(); });
  // The page fills in little by little.
  new ResizeObserver(() => { if (tour.open) place(); }).observe(document.body);
  $(document).on("shiny:value", () => { if (tour.open) setTimeout(place, 50); });

  document.querySelectorAll("[data-tour]").forEach((b) => b.addEventListener("click", start));
  Shiny.addCustomMessageHandler("colette-tour", (_) => start());
});
