// Texts of file notes, shared by the diff, file and Markdown views.

export const noteTexts = {
  filtered:
    "Shown as on disk: a git filter applies; the stored content may differ.",
  modeChanged: "File mode changed.",
  lineEndings:
    "Only the line endings differ on disk; git status lists it as modified.",
  symlink: "Symbolic link: the lines are its target.",
  unchanged: "No changes in this file.",
  noTextChange: "No changes in the text.",
  wsOnly: "No changes when whitespace is ignored.",
  tooSlow: "This diff took over 2 s, so it isn't shown.",
  notLocal: "Not in the local repo (partial clone).",
};
