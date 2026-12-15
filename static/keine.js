// 页面开着时定时报到；页面关掉一段时间后程序自行退出。
// 在一课的页面上、且页面可见时，每半分钟带上这一课的编号报到一次，用来累计阅读时长。
const lesson = document.body.dataset.lesson;
setInterval(() => {
  const reading = lesson && document.visibilityState === "visible";
  fetch(reading ? `/ping?lesson=${encodeURIComponent(lesson)}` : "/ping").catch(() => {});
}, 30_000);

// 点开参考资料算一次。
if (lesson) {
  for (const link of document.querySelectorAll("a[data-source]")) {
    link.addEventListener("click", () => navigator.sendBeacon(`/lesson/${encodeURIComponent(lesson)}/source`));
  }
}

// 有备课、出题、答疑或重讲在进行时定时刷新；正在输入时不刷新，免得冲掉写了一半的文字。
const seconds = Number(document.body.dataset.refresh);
if (seconds > 0) {
  setInterval(() => {
    const fields = [...document.querySelectorAll("textarea, input[name=topic]")];
    const typing =
      fields.some((f) => f.value.trim() !== f.defaultValue.trim()) ||
      document.activeElement?.matches("textarea, input:not([type=checkbox]):not([type=radio]), select");
    if (!typing) location.reload();
  }, seconds * 1000);
}
