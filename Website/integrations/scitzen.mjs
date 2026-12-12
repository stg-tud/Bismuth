// Compiles the scitzen documentation (documentation/) for the website.
// Runs before `astro build` / `astro dev`; in dev, recompiles when files in documentation/ change and reloads the browser.
// With scitzen-template.html.scim, each <article>.html contains only the article body; the title, toc, and flags are in
// the <article>.json written by `--html-metadata`. Both are written to target/scitzen (`--output`) and read by src/lib/scitzen.ts.
// The resources (images, linked source files, …) that the html references relative to documentation/<article>.html
// are published by the public/documentation/resources symlink to target/scitzen/resources.
import { execFile } from "node:child_process";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";
import { promisify } from "node:util";

const run = promisify(execFile);

/** @returns {import("astro").AstroIntegration} */
export default function scitzen() {
	const website = fileURLToPath(new URL("..", import.meta.url));
	const docs = path.join(website, "documentation");
	/** caches and default templates of scitzen */
	const scitzenOut = path.join(docs, "scitzen.out");
	/** final outputs, passed to src/lib/scitzen.ts as `import.meta.env.SCITZEN_OUT` */
	const out = path.join(website, "target/scitzen");
	const template = path.join(website, "scitzen-template.html.scim");
	/** coursier launcher of a pinned scitzen version, regenerate with:
	 * cs bootstrap de.rmgk.scitzen:scitzen_3:<version> -M scitzen.cli.ScitzenCommandline -f -o scitzen \
	 *   --java-opt --sun-misc-unsafe-memory-access=allow --java-opt --enable-native-access=ALL-UNNAMED \
	 *   --java-opt -XX:TieredStopAtLevel=1 --java-opt -XX:+UseParallelGC
	 */
	const launcher = path.join(website, "scitzen");

	/** compiles a single file (relative to documentation/; non-article files select nothing), or the whole project if `target` is "." */
	async function compile(logger, target = ".") {
		const start = Date.now();
		try {
			// scitzen writes warnings to stderr when not attached to a terminal
			const { stderr } = await run(launcher, ["compile", "--html", "--html-metadata", "--html-template", template, "--output", out, target], { cwd: docs });
			if (stderr.trim()) logger.warn(stderr.trim());
		} catch (e) {
			const reason = e.code === "ENOENT" ? `launcher ${launcher} missing` : `${e.stderr || e.stdout || e.message}`.trim();
			logger.error(`compiling documentation/ failed: ${reason}`);
			return false;
		}
		logger.info(`compiled ${target === "." ? "documentation/" : target} in ${Date.now() - start}ms`);
		return true;
	}

	return {
		name: "scitzen",
		hooks: {
			"astro:config:setup": async ({ command, logger, updateConfig }) => {
				updateConfig({ vite: { define: { "import.meta.env.SCITZEN_OUT": JSON.stringify(out) } } });
				if (command !== "dev" && command !== "build") return;
				const ok = await compile(logger);
				if (!ok && command === "build") throw new Error("scitzen compilation failed");
			},
			"astro:server:setup": ({ server, logger }) => {
				// changed files are compiled individually (scitzen only regenerates the output of the given file).
				// scitzen does not clean up the output of deleted articles, so deletions clear the output and rebuild everything
				const pending = new Set();
				let full = false;
				let timer;
				let running = Promise.resolve();
				const isSource = (file) => file.startsWith(docs + path.sep) && !file.startsWith(scitzenOut + path.sep);
				const schedule = (file, event) => {
					if (!isSource(file)) return;
					if (event === "unlink") full = true;
					else pending.add(path.relative(docs, file));
					clearTimeout(timer);
					timer = setTimeout(() => {
						const clean = full;
						const targets = clean ? ["."] : [...pending];
						pending.clear();
						full = false;
						running = running.then(async () => {
							if (clean) fs.rmSync(out, { recursive: true, force: true });
							let ok = true;
							for (const target of targets) ok = (await compile(logger, target)) && ok;
							if (ok) server.ws.send({ type: "full-reload" });
						});
					}, 200);
				};
				server.watcher.add(docs);
				server.watcher.on("change", (file) => schedule(file, "change"));
				server.watcher.on("add", (file) => schedule(file, "add"));
				server.watcher.on("unlink", (file) => schedule(file, "unlink"));
			},
		},
	};
}
