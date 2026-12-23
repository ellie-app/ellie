// How Ellie picks package versions, on packages made up for each case.
import assert from "node:assert/strict";
import { test } from "node:test";
import { applicationElmJson, conflicts, resolve } from "../../assets/src/Ellie/Compiler/resolve.js";

const core = { "elm/core": { "1.0.5": {} }, "elm/json": { "1.1.4": { "elm/core": "1.0.0 <= v < 2.0.0" } } };
const shipped = { "elm/core": "1.0.5", "elm/json": "1.1.4" };

// `packages` are every version there is, with what each depends on. Null is one
// that's gone, and a list starts with the elm-version it's for.
function sources(packages, preferred = {}) {
  const all = { ...core, ...packages };
  return {
    preferred: (name) => preferred[name] ?? [shipped[name]].filter(Boolean),
    published: async () => Object.fromEntries(Object.entries(all).map(([name, versions]) => [name, Object.keys(versions)])),
    elmJsonOf: async (name, version) => {
      const found = all[name]?.[version];
      if (!found) return null;
      const [elm, dependencies] = Array.isArray(found) ? found : ["0.19.0 <= v < 0.20.0", found];
      return { "elm-version": elm, dependencies };
    },
  };
}

const asks = (packages) => Object.entries(packages).map(([name, version]) => ({ name, version }));
const picked = async (...args) => {
  const versions = await resolve(...args);
  return versions && Object.fromEntries([...versions].filter(([name]) => !(name in core)));
};

test("the versions asked for and the preferred ones do without the list of versions", async () => {
  const world = sources({ "a/one": { "1.0.0": { "b/two": "1.0.0 <= v < 2.0.0" }, "1.1.0": {} }, "b/two": { "1.0.0": {}, "1.2.0": {} } }, { "b/two": ["1.0.0"] });
  world.published = () => assert.fail("asked for the list");
  assert.deepEqual(await picked(asks({ "a/one": "1.0.0" }), world), { "a/one": "1.0.0", "b/two": "1.0.0" });
});

test("a preferred version gives way only to a package it doesn't suit", async () => {
  const world = sources(
    {
      "a/one": { "1.0.0": { "c/three": "1.0.0 <= v < 2.0.0", "d/four": "1.0.0 <= v < 2.0.0" } },
      "b/two": { "1.0.0": { "c/three": "1.1.0 <= v < 2.0.0" } },
      "c/three": { "1.0.0": {}, "1.1.0": {}, "1.2.0": {} },
      "d/four": { "1.0.0": {}, "1.1.0": {} },
    },
    { "c/three": ["1.0.0", "1.1.0"], "d/four": ["1.0.0"] },
  );
  const before = { "a/one": "1.0.0", "c/three": "1.0.0", "d/four": "1.0.0" };
  assert.deepEqual(await picked(asks({ "a/one": "1.0.0" }), world), before);
  assert.deepEqual(await picked(asks({ "a/one": "1.0.0", "b/two": "1.0.0" }), world), {
    ...before,
    "b/two": "1.0.0",
    "c/three": "1.1.0",
  });
});

test("anything else gets the newest version that suits everyone", async () => {
  const world = sources({
    "a/one": { "1.0.0": { "c/three": "1.0.0 <= v < 2.0.0" } },
    "b/two": { "1.0.0": { "c/three": "1.0.0 <= v < 1.10.0" } },
    "c/three": { "1.2.0": {}, "1.9.0": {}, "1.10.0": {}, "2.0.0": {} },
  });
  assert.equal((await picked(asks({ "a/one": "1.0.0", "b/two": "1.0.0" }), world))["c/three"], "1.9.0");
});

test("goes back when the newest version turns out not to fit", async () => {
  const world = sources({
    "a/one": { "1.0.0": { "b/two": "1.0.0 <= v < 2.0.0", "c/three": "1.0.0 <= v < 2.0.0" } },
    "b/two": { "1.1.0": { "d/four": "2.0.0 <= v < 3.0.0" }, "1.0.0": { "d/four": "1.0.0 <= v < 2.0.0" } },
    "c/three": { "1.1.0": { "d/four": "1.0.0 <= v < 2.0.0" }, "1.0.0": { "d/four": "1.0.0 <= v < 2.0.0" } },
    "d/four": { "1.0.0": {}, "2.0.0": {} },
  });
  assert.deepEqual(await picked(asks({ "a/one": "1.0.0" }), world), {
    "a/one": "1.0.0",
    "b/two": "1.0.0",
    "c/three": "1.1.0",
    "d/four": "1.0.0",
  });
});

test("a version that's gone or for another Elm makes only that package move", async () => {
  const world = sources({
    "a/one": { "2.3.0": null, "2.3.1": {}, "3.0.0": {} },
    "b/two": { "1.0.0": ["0.18.0 <= v < 0.19.0", {}], "1.1.0": ["0.19.0 <= v < 0.19.1", {}], "1.2.0": {} },
    "c/three": { "1.0.0": {}, "1.1.0": {} },
  });
  assert.deepEqual(await picked(asks({ "a/one": "2.3.0", "b/two": "1.0.0", "c/three": "1.0.0" }), world), {
    "a/one": "2.3.1",
    "b/two": "1.2.0",
    "c/three": "1.0.0",
  });
});

test("another major version is never picked", async () => {
  const world = sources({ "a/one": { "1.0.0": null, "2.0.0": {} } });
  assert.equal(await picked(asks({ "a/one": "1.0.0" }), world), null);
});

// Ten packages that each need one of nine others for themselves. Finding out
// that this can't work takes millions of tries.
test("the search ends", async () => {
  const holes = Array.from({ length: 9 }, (_, hole) => `hole/n${hole}`);
  const birds = Array.from({ length: 10 }, (_, bird) => `bird/n${bird}`);
  const world = sources({
    ...Object.fromEntries(holes.map((name) => [name, Object.fromEntries(birds.map((_, bird) => [`${bird + 1}.0.0`, {}]))])),
    ...Object.fromEntries(
      birds.map((name, bird) => [
        name,
        Object.fromEntries(holes.map((hole, i) => [`1.${i}.0`, { [hole]: `${bird + 1}.0.0 <= v < ${bird + 2}.0.0` }])),
      ]),
    ),
  });
  const { elmJsonOf } = world;
  let looks = 0;
  world.elmJsonOf = (name, version) => {
    if (++looks > 100_000) throw new Error("still searching");
    return elmJsonOf(name, version);
  };
  assert.equal(await resolve(asks(Object.fromEntries(birds.map((name) => [name, "1.0.0"]))), world), null);
});

test("a failed download isn't mistaken for a version that's gone", async () => {
  const world = sources({ "a/one": { "1.0.0": {}, "1.1.0": {} } });
  const { elmJsonOf } = world;
  world.elmJsonOf = async (name, version) => {
    if (name === "a/one" && version === "1.0.0") throw new Error("offline");
    return elmJsonOf(name, version);
  };
  await assert.rejects(resolve(asks({ "a/one": "1.0.0" }), world), /offline/);
});

test("conflicts names who needs what", async () => {
  const world = sources({
    "a/one": { "1.0.0": { "b/two": "2.0.0 <= v < 3.0.0", "c/three": "1.0.0 <= v < 2.0.0" } },
    "b/two": { "1.4.0": {}, "2.0.0": {} },
    "c/three": { "1.0.0": {} },
  });
  const packages = asks({ "a/one": "1.0.0", "b/two": "1.4.0" });
  assert.equal(await resolve(packages, world), null);
  assert.deepEqual(await conflicts(packages, world), [
    {
      name: "b/two",
      needs: [
        { by: "a/one 1.0.0", constraint: "2.0.0 <= v < 3.0.0" },
        { by: null, constraint: "1.4.0 <= v < 2.0.0" },
      ],
    },
  ]);
});

test("elm.json tells direct packages from indirect ones", async () => {
  const packages = asks({ "elm/json": "1.1.4" });
  const { dependencies } = JSON.parse(applicationElmJson(packages, await resolve(packages, sources({}))));
  assert.deepEqual(dependencies, { direct: { "elm/json": "1.1.4" }, indirect: { "elm/core": "1.0.5" } });
});
