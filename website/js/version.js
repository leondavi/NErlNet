/* ==========================================================================
   version.js — the ONE place that holds the version shown on the website.
   Every page (hero, rail badge, footer, citation formats) reads these values
   at load time; HTML never hard-codes them.

   NERLNET_VERSION   the current version (mirrors VERSION / CITATION.cff)
   NERLNET_RELEASED  CITATION.cff "date-released"
   NERLNET_LATEST    the latest published release; when it differs from
                     NERLNET_VERSION the site labels the current version
                     "in development". For a release, set both to the same
                     value and update NERLNET_RELEASED.
   ========================================================================== */

export const NERLNET_VERSION = '1.7.2';
export const NERLNET_CODENAME = 'Serotonin';   // release name of the 1.7 line (RELEASE_NAME)
export const NERLNET_RELEASED = '2026-12-23';
export const NERLNET_LATEST = '1.7.1';
