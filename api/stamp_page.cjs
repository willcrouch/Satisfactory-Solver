// Tags the page's files with a version made from their contents. Run it after any
// change in docs/:   node api/stamp_page.cjs
// Without it a browser can load a new page with old, still cached, solver files.
const fs = require("fs"), path = require("path"), crypto = require("crypto");
const docs = path.join(__dirname, "..", "docs");
const read = (file) => fs.readFileSync(path.join(docs, file), "utf8").replace(/\r\n/g, "\n");
const untag = (html) => html.replace(/data-version="\w+"/, 'data-version="0"').replace(/\?v=\w+"/g, '?v=0"');

const version = () => {
  const hash = crypto.createHash("sha256").update(untag(read("index.html")));
  for (const file of ["app.js", "solver.js", "styles.css", "game_data.json"]) hash.update(read(file));
  return hash.digest("hex").slice(0, 10);
};
const isStale = () => {
  const v = version(), html = read("index.html");
  return !html.includes(`data-version="${v}"`) || (html.match(/\?v=(\w+)"/g) ?? []).some((tag) => tag !== `?v=${v}"`) ||
    !fs.existsSync(path.join(docs, "version.txt")) || read("version.txt").trim() !== v;
};
module.exports = { isStale };

if (require.main === module) {
  const v = version();
  fs.writeFileSync(path.join(docs, "index.html"), untag(read("index.html")).replace('data-version="0"', `data-version="${v}"`).replace(/\?v=0"/g, `?v=${v}"`));
  fs.writeFileSync(path.join(docs, "version.txt"), v + "\n");
  console.log("Page version", v);
}
