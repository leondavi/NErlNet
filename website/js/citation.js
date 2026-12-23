/* ==========================================================================
   citation.js — citation formats generated from the repository's CITATION.cff
   The object below mirrors /CITATION.cff field-for-field. When CITATION.cff
   changes (e.g. a new release), update CFF here; every format on the page is
   derived from it.
   The release version and date come from js/version.js.
   ========================================================================== */

import { NERLNET_VERSION, NERLNET_RELEASED } from './version.js';

export const CFF = {
  cffVersion: '1.2.0',
  message: 'If you use this software, please cite it as below.',
  authors: [
    { familyNames: 'Leon', givenNames: 'David', orcid: 'https://orcid.org/0000-0001-8036-9964' },
    { familyNames: 'Ben-Shimol', givenNames: 'Yehuda', orcid: 'https://orcid.org/0000-0002-4905-2085' },
  ],
  title: 'NErlNet',
  version: NERLNET_VERSION,
  dateReleased: NERLNET_RELEASED,
  url: 'https://github.com/leondavi/NErlNet',
};

const MONTHS = ['jan', 'feb', 'mar', 'apr', 'may', 'jun', 'jul', 'aug', 'sep', 'oct', 'nov', 'dec'];

const year = (c) => c.dateReleased.slice(0, 4);
const monthIdx = (c) => parseInt(c.dateReleased.slice(5, 7), 10) - 1;

/** BibTeX @software entry (same key/fields convention as GitHub's "Cite this repository"). */
export function toBibTeX(c = CFF) {
  const key = `${c.authors[0].familyNames.replace(/[^A-Za-z]/g, '')}_${c.title.replace(/[^A-Za-z0-9]/g, '')}_${year(c)}`;
  const authors = c.authors.map((a) => `${a.familyNames}, ${a.givenNames}`).join(' and ');
  const fields = [
    ['author', `{${authors}}`],
    ['title', `{{${c.title}}}`],
    ['version', `{${c.version}}`],
    ['year', `{${year(c)}}`],
    ['month', MONTHS[monthIdx(c)]],
    ['url', `{${c.url}}`],
  ];
  const w = Math.max(...fields.map(([k]) => k.length));
  return `@software{${key},\n${fields.map(([k, v]) => `  ${k.padEnd(w)} = ${v}`).join(',\n')}\n}`;
}

/** APA 7 style reference for software. */
export function toAPA(c = CFF) {
  const names = c.authors.map((a) => {
    const initials = a.givenNames.split(/[\s-]+/).filter(Boolean).map((g) => `${g[0]}.`).join(' ');
    return `${a.familyNames}, ${initials}`;
  });
  let list;
  if (names.length === 1) list = names[0];
  else if (names.length === 2) list = `${names[0]}, & ${names[1]}`;
  else list = `${names.slice(0, -1).join(', ')}, & ${names[names.length - 1]}`;
  return `${list} (${year(c)}). ${c.title} (Version ${c.version}) [Computer software]. ${c.url}`;
}

/** Re-emit the CITATION.cff YAML. */
export function toCFF(c = CFF) {
  const authors = c.authors.map((a) =>
    `- family-names: "${a.familyNames}"\n  given-names: "${a.givenNames}"\n  orcid: "${a.orcid}"`).join('\n');
  return [
    `cff-version: ${c.cffVersion}`,
    `message: "${c.message}"`,
    'authors:',
    authors,
    `title: "${c.title}"`,
    `version: ${c.version}`,
    `date-released: ${c.dateReleased}`,
    `url: "${c.url}"`,
  ].join('\n');
}
