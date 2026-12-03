// Links from the answers back to the viewer, so a moment can be cited and opened.
// The link format is the viewer's own (url-params.js buildShareUrl), the single source of it.

const { buildShareUrl } = require("../url-params.js");

const SECTION = 987654321;
const GROUP = 987654322;

// source: from resolveLink. Returns null when there is nothing to link to (a local file).
function createLinker(source) {
  if (!source.replayUrl) return null;

  const build = (section, group) =>
    source.viewerBase + buildShareUrl(source.replayUrl, section, group, false, source.choices, source.language);

  return {
    // The link to one step. The viewer reads a missing section or group as 0.
    to: (section, group) => build(section, group),
    // One link with slots, for answers that mention many steps.
    template: build(SECTION, GROUP).replace(String(SECTION), "{section}").replace(String(GROUP), "{group}"),
  };
}

const HOW_TO_LINK =
  "Cite a step as a markdown link by filling the template, e.g. [turn 7, step 4](…section=7&group=4…): replace {section} and {group} with the step's numbers (the `section.group` position, e.g. 7.4).";

// The line that goes at the top of a multi-step answer.
function linkHeader(linker) {
  return linker
    ? `Viewer link template: ${linker.template}\n${HOW_TO_LINK}\n`
    : "No viewer links: the source is a local file outside the repository, which the viewer cannot open by address.\n";
}

module.exports = { createLinker, linkHeader, HOW_TO_LINK };
