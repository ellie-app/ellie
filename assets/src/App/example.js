// Links with a whole program in them, which other sites make to open their
// examples:
//
//   /a/example/v1?title=…&elmcode=…&htmlcode=…&packages=elm/json@1.1.4&packages=…
//
// They open as a new project. Answers with its draft (see Ellie.Draft), or null
// at any other address. What was being worked on stays in localStorage until
// this one is edited.
export function openExample() {
  if (location.pathname !== "/a/example/v1") return null;
  const query = new URLSearchParams(location.search);
  history.replaceState(null, "", "/new");
  const packages = query
    .getAll("packages")
    .map((text) => text.match(/^([\w-]+\/[\w-]+)@(\d+\.\d+\.\d+)$/))
    .filter(Boolean)
    .map(([, name, version]) => ({ name, version }));
  return {
    title: query.get("title") ?? "",
    elm: query.get("elmcode") ?? "",
    html: query.get("htmlcode") ?? "",
    // Without any, it gets the packages a new project has.
    ...(packages.length > 0 && { packages }),
  };
}
