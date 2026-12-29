import assert from "node:assert/strict";
import { execFileSync, spawnSync } from "node:child_process";
import fs from "node:fs";
import os from "node:os";
import path from "node:path";
import test from "node:test";
import { fileURLToPath } from "node:url";

const script = fileURLToPath(
  new URL("./publishWebsiteRelease.sh", import.meta.url),
);
const git = (cwd, ...args) =>
  execFileSync("git", args, {
    cwd,
    encoding: "utf8",
    stdio: ["ignore", "pipe", "pipe"],
  }).trim();
const linuxWorkflow = { skip: process.platform === "win32" };

function fixture(t, { release = "v13", preview = true } = {}) {
  const root = fs.mkdtempSync(
    path.join(os.tmpdir(), "rescript-website-release-"),
  );
  t.after(() => fs.rmSync(root, { recursive: true, force: true }));
  const origin = path.join(root, "origin.git");
  git(root, "init", "--bare", origin);
  const seed = path.join(root, "seed");
  git(root, "init", "-b", "v12", seed);
  git(seed, "config", "user.name", "Test");
  git(seed, "config", "user.email", "test@example.invalid");
  fs.mkdirSync(path.join(seed, "data/api"), { recursive: true });
  fs.writeFileSync(path.join(seed, "data/api/api.json"), "v12\n");
  git(seed, "add", "data/api");
  git(seed, "commit", "-m", "Production API");
  git(seed, "branch", "v11");
  if (preview) {
    git(seed, "switch", "-c", "v13");
    fs.writeFileSync(path.join(seed, "data/api/api.json"), "v13\n");
    git(seed, "commit", "-am", "Preview API");
  }
  git(seed, "remote", "add", "origin", origin);
  git(seed, "push", "--all", "origin");
  git(origin, "symbolic-ref", "HEAD", "refs/heads/v12");
  const website = path.join(root, "website");
  git(
    root,
    "clone",
    "--depth",
    "1",
    "--branch",
    release,
    `file://${origin}`,
    website,
  );
  const before = Object.fromEntries(
    ["v11", "v12", ...(preview ? ["v13"] : [])].map(branch => [
      branch,
      git(origin, "rev-parse", branch),
    ]),
  );
  const deploy = version =>
    spawnSync("bash", [script, version, release], {
      cwd: website,
      encoding: "utf8",
    });
  const expectOneCommit = (branch, subject, expectedBody) => {
    assert.equal(git(origin, "rev-parse", `${branch}^`), before[branch]);
    assert.equal(git(origin, "log", "-1", "--format=%s", branch), subject);
    assert.equal(
      git(origin, "show", `${branch}:data/api/api.json`),
      expectedBody,
    );
  };
  return { origin, website, before, deploy, expectOneCommit };
}

test(
  "a v13 release pushes its API docs and deploys v12 without copying v13 API data",
  linuxWorkflow,
  t => {
    const f = fixture(t);
    fs.writeFileSync(path.join(f.website, "data/api/api.json"), "new v13\n");
    fs.writeFileSync(
      path.join(f.website, "unrelated-generated-file"),
      "not committed\n",
    );
    const result = f.deploy("13.0.0-alpha.9");
    assert.equal(result.status, 0, result.stderr);
    f.expectOneCommit("v13", "Update API docs for v13.0.0-alpha.9", "new v13");
    f.expectOneCommit("v12", "Deploy playground for v13.0.0-alpha.9", "v12");
    assert.equal(git(f.origin, "rev-parse", "v11"), f.before.v11);
    assert.equal(
      git(f.origin, "diff", "--name-only", "v13^", "v13"),
      "data/api/api.json",
    );
    assert.equal(git(f.origin, "diff", "--name-only", "v12^", "v12"), "");
  },
);

test(
  "unchanged API documents still trigger both active sites exactly once",
  linuxWorkflow,
  t => {
    const f = fixture(t, { release: "v12" });
    const result = f.deploy("12.3.2");
    assert.equal(result.status, 0, result.stderr);
    f.expectOneCommit("v12", "Deploy playground for v12.3.2", "v12");
    f.expectOneCommit("v13", "Deploy playground for v12.3.2", "v13");
    for (const branch of ["v12", "v13"]) {
      assert.equal(
        git(f.origin, "diff", "--name-only", `${branch}^`, branch),
        "",
      );
    }
    assert.equal(git(f.origin, "rev-parse", "v11"), f.before.v11);
  },
);

test(
  "without a next-major branch only production is deployed",
  linuxWorkflow,
  t => {
    const f = fixture(t, { release: "v12", preview: false });
    const result = f.deploy("12.3.2");
    assert.equal(result.status, 0, result.stderr);
    f.expectOneCommit("v12", "Deploy playground for v12.3.2", "v12");
    assert.equal(git(f.origin, "rev-parse", "v11"), f.before.v11);
  },
);

test(
  "an atomically rejected deployment push does not advance either site",
  linuxWorkflow,
  t => {
    const f = fixture(t);
    const hook = path.join(f.origin, "hooks", "update");
    fs.writeFileSync(hook, '#!/bin/sh\n[ "$1" != refs/heads/v12 ]\n', {
      mode: 0o755,
    });
    const result = f.deploy("13.0.0-alpha.9");
    assert.notEqual(result.status, 0);
    for (const branch of Object.keys(f.before)) {
      assert.equal(git(f.origin, "rev-parse", branch), f.before[branch]);
    }
  },
);
