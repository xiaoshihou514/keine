// 思考题：记下作答前展开过几条提示，随答案一起提交。提示一条接一条出现（见样式表）。
for (const question of document.querySelectorAll("[data-question]")) {
  const counter = question.querySelector("[data-hints]");
  const hints = question.querySelectorAll("details.hint");
  hints.forEach((hint, index) => {
    hint.addEventListener("toggle", () => {
      if (hint.open) counter.value = String(Math.max(Number(counter.value), index + 1));
    });
  });
}

// 有批改、答疑或备课在进行时定时刷新；正在输入时不刷新，免得冲掉写了一半的文字。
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
