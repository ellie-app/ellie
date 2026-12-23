// Works out a project's elm.json from the packages it asks for: a version for
// each of them, and for every package those need in turn. Nothing here needs a
// browser or the network, so scripts can use it too.

// The compiler's version.
const ELM = "0.19.3";

// Every application needs elm/json (for flags and ports), even when none of
// its packages do.
const REQUIRED = { "elm/json": "1.0.0 <= v < 2.0.0" };

// Without an end, the search through packages that don't go together can take
// forever. Of the 4,756 package lists in old Ellie's database, 99% take 40
// tries or fewer, and the longest search that finds something takes 571.
const MAX_TRIES = 1000;

// Rules: which versions will do for a package a project asks for, best first.
// `versions` are all there are, best first.
export const exactly = (asked) => [asked];
// Later ones with the same major version. Elm makes sure those only add things.
export const compatible = (asked, versions) =>
  versions.filter((version) => version.split(".")[0] === asked.split(".")[0] && compare(version, asked) >= 0);
// The same, but moving away from the one asked for only if it has to.
export const closest = (asked, versions) => [...new Set([asked, ...compatible(asked, versions)])];
export const any = (_asked, versions) => versions;

// A Map from name to version with everything a project needs, or null if no
// versions go together.
//
//   packages   what the project asks for: [{ name, version }]
//   sources
//     shipped    Map from name to the version that takes no download. It's
//                used wherever it will do.
//     published  async () => every version there is: { name: [version] }
//     elmJsonOf  async (name, version) => a package's elm.json, or null when
//                that version can't be had
//   rules      in the order to try them
export async function resolve(packages, sources, rules = [exactly, closest]) {
  const attempt = (rule, versionsOf) => {
    const wanted = new Map(
      Object.entries(REQUIRED).map(([name, constraint]) => [name, versionsOf(name).filter(within(constraint))]),
    );
    // By name, so that the order they were added in makes no difference.
    for (const { name, version } of [...packages].sort((a, b) => (a.name < b.name ? -1 : 1))) {
      wanted.set(name, rule(version, versionsOf(name)));
    }
    return search(wanted, versionsOf, sources.elmJsonOf);
  };

  // Often a project needs nothing but what it asks for and what's shipped, and
  // then it makes no difference what else there is.
  const found = await attempt(rules[0], onlyShipped(sources));
  if (found) return found;
  const versionsOf = await everything(sources);
  for (const rule of rules) {
    const found = await attempt(rule, versionsOf);
    if (found) return found;
  }
  return null;
}

const onlyShipped =
  ({ shipped }) =>
  (name) =>
    shipped.has(name) ? [shipped.get(name)] : [];

// Best first: the one that's shipped, then from new to old.
async function everything(sources) {
  const published = await sources.published();
  return (name) => [
    ...new Set([...onlyShipped(sources)(name), ...[...(published[name] ?? [])].sort((a, b) => compare(b, a))]),
  ];
}

// Elm's own search takes packages by name, and doesn't finish on some real
// projects. Taking the one with the fewest versions left to choose from runs
// into conflicts right away instead.
async function search(wanted, versionsOf, elmJsonOf) {
  let tries = 0;

  // `open` has the versions left for each package that has none yet.
  async function choose(open, chosen) {
    if (open.size === 0) return chosen;
    // Nearly all of these will be needed, so let them download together.
    for (const [name, [version]] of open) if (version) elmJsonOf(name, version).catch(() => {});

    const [name, versions] = [...open].reduce((a, b) => (b[1].length < a[1].length ? b : a));
    for (const version of versions) {
      if (++tries > MAX_TRIES) return null;
      const elmJson = await elmJsonOf(name, version);
      if (!elmJson || !within(elmJson["elm-version"])(ELM)) continue;

      const rest = new Map(open);
      rest.delete(name);
      const fits = Object.entries(elmJson.dependencies).every(([dependency, constraint]) => {
        if (chosen.has(dependency)) return within(constraint)(chosen.get(dependency));
        const left = (rest.get(dependency) ?? versionsOf(dependency)).filter(within(constraint));
        rest.set(dependency, left);
        return left.length > 0;
      });
      const found = fits && (await choose(rest, new Map(chosen).set(name, version)));
      if (found) return found;
    }
    return null;
  }

  return choose(wanted, new Map());
}

// What stands in the way when `resolve` finds nothing: the packages no version
// of which suits everything in the project that needs them, as
// [{ name, needs: [{ by, constraint }] }], where `by` is a package, or null for
// the project itself. It only looks at the project's own packages, not at what
// those need in turn, so it can come up empty.
export async function conflicts(packages, sources) {
  const needs = new Map();
  const need = (name, by, constraint) => needs.set(name, [...(needs.get(name) ?? []), { by, constraint }]);
  for (const { name, version } of packages) {
    need(name, null, `${version} <= v < ${Number(version.split(".")[0]) + 1}.0.0`);
    const elmJson = await sources.elmJsonOf(name, version);
    for (const [dependency, constraint] of Object.entries(elmJson?.dependencies ?? {})) {
      need(dependency, `${name} ${version}`, constraint);
    }
  }
  const versionsOf = await everything(sources);
  return [...needs]
    .filter(([name, all]) => !versionsOf(name).some((version) => all.every(({ constraint }) => within(constraint)(version))))
    .map(([name, all]) => ({ name, needs: all }));
}

// The elm.json for what `resolve` found.
export function applicationElmJson(packages, versions) {
  const direct = new Set(packages.map(({ name }) => name));
  const sorted = [...versions].sort(([a], [b]) => a.localeCompare(b));
  return JSON.stringify({
    type: "application",
    "source-directories": ["src"],
    "elm-version": ELM,
    dependencies: {
      direct: Object.fromEntries(sorted.filter(([name]) => direct.has(name))),
      indirect: Object.fromEntries(sorted.filter(([name]) => !direct.has(name))),
    },
    "test-dependencies": { direct: {}, indirect: {} },
  });
}

// Whether a version is in a range like "1.0.0 <= v < 2.0.0".
function within(constraint) {
  const [low, lowOp, , highOp, high] = constraint.split(" ");
  const ordered = (a, op, b) => (op === "<" ? compare(a, b) < 0 : compare(a, b) <= 0);
  return (version) => ordered(low, lowOp, version) && ordered(version, highOp, high);
}

function compare(a, b) {
  const [x, y] = [a, b].map((version) => version.split(".").map(Number));
  return x[0] - y[0] || x[1] - y[1] || x[2] - y[2];
}
