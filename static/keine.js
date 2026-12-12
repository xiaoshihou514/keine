// 页面开着时每分钟报到一次；页面关掉一段时间后程序自行退出。
setInterval(() => fetch("/ping").catch(() => {}), 60_000);

// 有答疑或备课在进行时定时刷新；正在输入时不刷新，免得冲掉写了一半的文字。
const seconds = Number(document.body.dataset.refresh);
if (seconds > 0) {
  setInterval(() => {
    const fields = [...document.querySelectorAll("textarea, input[name=topic]")];
    const typing =
      fields.some((f) => f.value.trim() !== f.defaultValue.trim()) ||
      document.activeElement?.matches("textarea, input, select");
    if (!typing) location.reload();
  }, seconds * 1000);
}
