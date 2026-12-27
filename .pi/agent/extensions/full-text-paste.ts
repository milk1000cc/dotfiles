import { CustomEditor, type ExtensionAPI } from "@earendil-works/pi-coding-agent";

export default function fullTextPaste(pi: ExtensionAPI) {
  pi.on("session_start", (_event, ctx) => {
    if (!ctx.hasUI) return;

    ctx.ui.setEditorComponent((tui, theme, keybindings) => {
      const editor = new CustomEditor(tui, theme, keybindings, { embedWorkingStatus: true });

      // Pi にペーストの分割受信と画像処理を任せ、折りたたみを行う内部メソッドだけ差し替える。
      Object.assign(editor, {
        handlePaste(raw: string) {
          // tmux が CSI-u に変換した制御文字を戻し、改行とタブ以外は除去する。
          const text = raw
            .replace(/\x1b\[(\d+);5u/g, (match, code) => {
              const key = Number(code);
              return (key >= 65 && key <= 90) || (key >= 97 && key <= 122)
                ? String.fromCharCode(key & 31)
                : match;
            })
            .replace(/(?![\t\r\n])\p{Cc}/gu, "");

          const { line, col } = editor.getCursor();
          const before = editor.getLines()[line]?.[col - 1] ?? "";
          const space = /^[/~.]/.test(text) && /\w/.test(before) ? " " : "";
          editor.insertTextAtCursor(space + text);
        },
      });
      return editor;
    });
  });
}
