// The draft being edited (see Ellie.Draft) and the settings live in
// localStorage. The editor writes both; the embed reads them.
const DRAFT_KEY = "ellie:draft";
const SETTINGS_KEY = "ellie:settings";

const load = (key) => {
  try {
    return JSON.parse(localStorage.getItem(key));
  } catch {
    return null;
  }
};

// Storage can be blocked or full. The editor still works then, it just forgets.
const save = (key, value) => {
  try {
    localStorage.setItem(key, JSON.stringify(value));
  } catch {}
};

export const loadDraft = () => load(DRAFT_KEY);
export const loadSettings = () => load(SETTINGS_KEY);
export const saveDraft = (draft) => save(DRAFT_KEY, draft);
export const saveSettings = (settings) => save(SETTINGS_KEY, settings);

// The project whose program is starting. An endless loop freezes the page
// before the program is up, so then it's still here the next time.
const STARTING_KEY = "ellie:starting";
// /new is another address of /.
const project = () => location.pathname.replace(/^\/new\/?$/, "/");

export const markStarting = () => save(STARTING_KEY, project());
export const markStarted = () => save(STARTING_KEY, null);
export const neverStarted = () => load(STARTING_KEY) === project();
