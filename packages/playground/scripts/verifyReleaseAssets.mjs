// @ts-check

import { createHash } from "node:crypto";
import { setTimeout as delay } from "node:timers/promises";

const cdn = "https://cdn.rescript-lang.org/playground-bundles/";

// Check the public URL that the website deployment actually fetches, not a
// cache-busted URL or the private R2 origin. A previously cached 404 or stale
// catalogue is a release blocker, not permission to deploy an incomplete site.
/**
 * @typedef {{attempts?: number, fetchFile?: typeof fetch, wait?: (ms: number) => Promise<unknown>}} VerificationOptions
 * @param {string} name
 * @param {(response: Response) => Promise<void>} check
 * @param {VerificationOptions} [options]
 */
async function waitForPublicFile(
  name,
  check,
  { attempts = 6, fetchFile = fetch, wait = delay } = {},
) {
  const url = new URL(name, cdn);
  let lastError;
  for (let attempt = 1; attempt <= attempts; attempt++) {
    try {
      const response = await fetchFile(url, { signal: AbortSignal.timeout(30_000) });
      if (!response.ok) {
        await response.body?.cancel();
        throw new Error(`HTTP ${response.status}`);
      }
      await check(response);
      console.log(`Verified public ${url}`);
      return;
    } catch (error) {
      lastError = error;
      if (attempt < attempts) {
        const message = error instanceof Error ? error.message : String(error);
        console.warn(`Waiting for ${url} (${attempt}/${attempts}): ${message}`);
        await wait(5000);
      }
    }
  }
  throw new Error(
    `Public CDN asset unavailable: ${url}. Check the CDN cache and retry the release.`,
    { cause: lastError },
  );
}

// The catalogue publication is allowed only after the actual archived bytes
// are readable from the public CDN. Verify the catalogue before returning to
// the release workflow, which then pushes the website deployment commits.
/**
 * @param {string} tag
 * @param {Buffer} archiveBytes
 * @param {() => void | Promise<void>} publish
 * @param {VerificationOptions} [options]
 */
export async function publishVerifiedCatalogue(tag, archiveBytes, publish, options) {
  const expected = createHash("sha256").update(archiveBytes).digest("hex");
  await waitForPublicFile(
    `${tag}.tar.zst`,
    async response => {
      const actual = createHash("sha256")
        .update(Buffer.from(await response.arrayBuffer()))
        .digest("hex");
      if (actual !== expected) {
        throw new Error("Archive checksum does not match the uploaded bundle");
      }
    },
    options,
  );
  await publish();
  await waitForPublicFile(
    "versions.json",
    async response => {
      const versions = await response.json();
      if (!Array.isArray(versions) || !versions.includes(tag)) {
        throw new Error(`Release ${tag} is absent from the public catalogue`);
      }
    },
    options,
  );
}
