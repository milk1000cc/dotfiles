import { SessionManager, type ExtensionAPI } from "@earendil-works/pi-coding-agent";
import { lstat, unlink } from "node:fs/promises";

const retentionMs = 30 * 24 * 60 * 60 * 1000; // 30 日

export default function sessionCleanup(pi: ExtensionAPI) {
  pi.on("session_start", async (event, ctx) => {
    if (event.reason !== "startup") return;

    // 全プロジェクトで共有している sessionDir を使う。--no-session の場合は処理しない。
    const dir = ctx.sessionManager.getSessionDir();
    if (!dir) return;

    const cutoff = Date.now() - retentionMs;
    const currentId = ctx.sessionManager.getSessionId();
    const currentFile = ctx.sessionManager.getSessionFile();
    let deleted = 0;

    for (const session of await SessionManager.listAll(dir)) {
      if (session.id === currentId || session.path === currentFile || session.modified.getTime() > cutoff) continue;

      try {
        const file = await lstat(session.path);
        if (!file.isFile() || file.mtimeMs > cutoff) continue;
        await unlink(session.path);
        deleted++;
      } catch (error) {
        if ((error as NodeJS.ErrnoException).code !== "ENOENT") {
          console.warn("Failed to delete inactive session:", error);
        }
      }
    }

    if (deleted > 0 && ctx.hasUI) {
      ctx.ui.notify(`Deleted ${deleted} inactive ${deleted === 1 ? "session" : "sessions"}.`, "info");
    }
  });
}
