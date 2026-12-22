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

export const loadDraft = () => load(DRAFT_KEY);
export const loadSettings = () => load(SETTINGS_KEY);
export const saveDraft = (draft) => localStorage.setItem(DRAFT_KEY, JSON.stringify(draft));
export const saveSettings = (settings) => localStorage.setItem(SETTINGS_KEY, JSON.stringify(settings));
