-- Puts a "this blog has moved to Substack" box at the top of every blog post
-- (blog/<slug>/index.qmd), just under the title block. The blog listing page
-- (blog/index.qmd) is skipped. To leave a post out, set in its YAML:
--   newsletter-callout: false
-- Registered in _quarto.yml (not blog/_metadata.yml) so that
-- _substack/render-substack.sh, which copies blog/_metadata.yml, doesn't pick it up.
-- The form inside comes from _includes/newsletter.html; the link is the no-JS fallback.

local BOX = [[
<div class="nl-box nl-callout" role="note" aria-labelledby="nl-moved-title">
<p class="nl-title" id="nl-moved-title">My blog has moved to Substack.</p>
<p>I now write on a different platform, so I encourage you to subscribe.</p>
<div class="nl-slot" data-place="post-top"><a class="nl-fallback" href="https://posts.carlislerainey.com/subscribe">Subscribe on Substack</a></div>
<p class="nl-after">This post will stay here for now, so read on below.</p>
</div>
]]

function Pandoc(doc)
  if not quarto.doc.is_format("html") then return nil end
  local f = quarto.doc.input_file or ""
  if not f:match("/blog/[^/]+/index%.qmd$") then return nil end
  if doc.meta["newsletter-callout"] == false then return nil end
  table.insert(doc.blocks, 1, pandoc.RawBlock("html", BOX))
  return doc
end
