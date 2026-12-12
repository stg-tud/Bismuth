// Reads the articles that scitzen writes with `scitzen compile --html --html-metadata` (see integrations/scitzen.mjs):
// <article>.html contains only the body (scitzen-template.html.scim), <article>.json the metadata.
import fs from "node:fs";
import path from "node:path";

// set by integrations/scitzen.mjs
const scitzenOut: string = import.meta.env.SCITZEN_OUT;

/** mirrors scitzen.cli.HtmlMetadata.Metadata */
export interface ScitzenMetadata {
	title: string;
	language: string;
	/** project relative path of the source document */
	source: string;
	/** file name of the html, next to the json */
	html: string;
	toc: { level: number; id: string; title: string }[];
	flags: { hardwrap: boolean; justify: boolean; sectionNumbers: boolean };
	features: string[];
}

export interface ScitzenDoc extends ScitzenMetadata {
	/** rendered article body, links are relative to the position of `<article>.html` */
	content: string;
}

export function loadDoc(article: string): ScitzenDoc {
	const full = path.join(scitzenOut, `${article}.json`);
	if (!fs.existsSync(full)) {
		throw new Error(`scitzen output missing: ${full} – is »${article}« the title of an article in documentation/?`);
	}
	const metadata: ScitzenMetadata = JSON.parse(fs.readFileSync(full, "utf8"));
	return { ...metadata, content: fs.readFileSync(path.join(scitzenOut, metadata.html), "utf8") };
}

/** css classes that correspond to the render flags of the article */
export function flagClasses(doc: ScitzenDoc) {
	return { "numbered-sections": doc.flags.sectionNumbers, hardwrap: doc.flags.hardwrap, justify: doc.flags.justify };
}
