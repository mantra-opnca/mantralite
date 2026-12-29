// A screenshot opens at its full size, and closes on a click or Escape. Without this script the
// link opens the picture itself.
document.addEventListener("click", (event) => {
  const link = event.target.closest(".shot a");
  if (!link || event.metaKey || event.ctrlKey || event.shiftKey || !window.HTMLDialogElement) return;
  event.preventDefault();
  const dialog = document.createElement("dialog");
  dialog.className = "zoom";
  dialog.setAttribute("aria-label", "Screenshot at full size");
  const picture = link.querySelector("img").cloneNode();
  picture.removeAttribute("width");
  picture.removeAttribute("height");
  dialog.append(picture);
  dialog.addEventListener("click", () => dialog.close());
  dialog.addEventListener("close", () => { dialog.remove(); link.focus(); });
  document.body.append(dialog);
  dialog.showModal();
});
