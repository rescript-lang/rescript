import assert from "node:assert/strict";
import test from "node:test";
import { publishVerifiedCatalogue } from "./verifyReleaseAssets.mjs";

const tag = "v13.0.0-alpha.9";
const archive = Buffer.from("archive bytes");
const archiveUrl = `https://cdn.rescript-lang.org/playground-bundles/${tag}.tar.zst`;
const catalogueUrl = "https://cdn.rescript-lang.org/playground-bundles/versions.json";

function fixture(replies) {
  const calls = [];
  return {
    calls,
    run: () => publishVerifiedCatalogue(
      tag,
      archive,
      () => calls.push("publish catalogue"),
      {
        attempts: 2,
        wait: async () => {},
        fetchFile: async url => {
          calls.push(url.href);
          assert.ok(replies.length, `Unexpected request ${url}`);
          return replies.shift();
        },
      },
    ),
  };
}

test("catalogue publication waits for the correct public archive and website deploy waits for catalogue visibility", async () => {
  const f = fixture([
    new Response("cached 404", { status: 404 }),
    new Response(archive),
    Response.json(["v13.0.0-alpha.8"]),
    Response.json([tag]),
  ]);
  await f.run();
  f.calls.push("website deploy");
  assert.deepEqual(f.calls, [
    archiveUrl,
    archiveUrl,
    "publish catalogue",
    catalogueUrl,
    catalogueUrl,
    "website deploy",
  ]);
});

test("a missing archive never advertises the version or triggers deployment", async () => {
  const f = fixture([
    new Response("cached 404", { status: 404 }),
    new Response("cached 404", { status: 404 }),
  ]);
  await assert.rejects(f.run(), /Public CDN asset unavailable.*tar\.zst/);
  assert.deepEqual(f.calls, [archiveUrl, archiveUrl]);
});

test("a stale archive with the right URL but wrong bytes is not advertised", async () => {
  const f = fixture([new Response("stale"), new Response("stale")]);
  await assert.rejects(f.run(), error => /checksum/.test(error.cause.message));
  assert.deepEqual(f.calls, [archiveUrl, archiveUrl]);
});

test("a stale public catalogue after upload blocks the website deployment", async () => {
  const f = fixture([
    new Response(archive),
    Response.json(["v13.0.0-alpha.8"]),
    Response.json(["v13.0.0-alpha.8"]),
  ]);
  await assert.rejects(f.run(), /Public CDN asset unavailable.*versions\.json/);
  assert.deepEqual(f.calls, [archiveUrl, "publish catalogue", catalogueUrl, catalogueUrl]);
});
