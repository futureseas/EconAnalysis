# Manuscript: cluster 4 aggregate harvest

The master copy is the Google Doc shared with coauthors:
https://docs.google.com/document/d/1Rec9xItLhY3l_atrhFOrmhlH88CDf42QvOGPKHCjWN4/edit

`c4_aggregate_harvest.md` is a read-only mirror of that doc, kept here so the
text has a git history. Do not edit it by hand: edit the Google Doc and re-sync.

## Rules for Claude Code

- Every change to the Google Doc is made in **suggestion mode**
  (`update_doc` with `writeControl.writeMode = "SUGGEST"`), so coauthors see it
  as a tracked change and accept or reject it. Never write in EDIT mode.
- Before suggesting changes, re-read the doc (it may have changed) and pass its
  `revisionId` as context.
- After a round of changes, re-sync the mirror and commit it.

## Sync

1. Read the doc with comments (Google Docs connector, `read_doc`,
   `commentsIncluded: true`) and save the JSON.
2. Convert:
   `Rscript gdoc_to_md.R <doc.json> c4_aggregate_harvest.md`
3. Commit the mirror.

In the mirror, pending suggestions appear as `{++inserted++}` / `{--deleted--}`,
and comments are listed at the end. Equations and figures appear only as
placeholders (`$[equation]$`, `![figure](inline-object)`): the Docs API does not
return their content.
