-- Comments are hard to read on diff backgrounds. In CodeDiff, comments on changed lines get the
-- `CodeDiffComment` color, while comments on unchanged lines and in other views keep their usual one.

local ns = vim.api.nvim_create_namespace('mcf_codediff_comments')

-- Buffers that currently carry the brightened comments, so they can be cleared once CodeDiff moves on
local decorated = {}

-- CodeDiff's line-level highlights that mark a changed line
local changed_line_groups = { CodeDiffLineInsert = true, CodeDiffLineDelete = true }

-- Treesitter captures of plain comments; TODO, NOTE and similar keep their own colors
local comment_captures = { ['comment'] = true, ['comment.documentation'] = true }

---Return the 0-based rows that CodeDiff highlights as changed in the buffer.
---@param bufnr integer
---@return table<integer, true>
local function changed_rows(bufnr)
  local rows = {}
  local marks = vim.api.nvim_buf_get_extmarks(bufnr, -1, 0, -1, { details = true, type = 'highlight' })
  for _, mark in ipairs(marks) do
    local row, details = mark[2], mark[4]
    if details and changed_line_groups[details.hl_group] then
      local end_row = details.end_row or row
      -- A range that ends at column 0 does not include its end row
      local last = details.end_col == 0 and end_row - 1 or end_row
      for r = row, last do
        rows[r] = true
      end
    end
  end
  return rows
end

---Highlight the parts of comments that lie on changed lines of the buffer.
---@param bufnr integer
local function brighten_changed_comments(bufnr)
  if not vim.api.nvim_buf_is_valid(bufnr) then return end
  local rows = changed_rows(bufnr)
  local first, last = math.huge, -1
  for r in pairs(rows) do
    first, last = math.min(first, r), math.max(last, r)
  end
  if last < 0 then return end
  local parser = vim.treesitter.get_parser(bufnr, nil, { error = false })
  if not parser then return end
  parser:parse({ first, last + 1 })
  decorated[bufnr] = true
  parser:for_each_tree(function(tree, ltree)
    local query = vim.treesitter.query.get(ltree:lang(), 'highlights')
    if not query then return end
    for id, node in query:iter_captures(tree:root(), bufnr, first, last + 1) do
      if comment_captures[query.captures[id]] then
        local sr, sc, er, ec = node:range()
        for r = math.max(sr, first), math.min(er, last) do
          local line = vim.api.nvim_buf_get_lines(bufnr, r, r + 1, false)[1] or ''
          local col, end_col = r == sr and sc or 0, r == er and ec or #line
          if rows[r] and end_col > col then
            vim.api.nvim_buf_set_extmark(bufnr, ns, r, col, {
              end_row = r,
              end_col = end_col,
              hl_group = 'CodeDiffComment',
              priority = 250, -- Above CodeDiff's character highlights, whose background still shows
            })
          end
        end
      end
    end
  end)
end

---Give comments in deleted lines of the inline layout the same color. CodeDiff draws these lines
---with its own groups that merge the syntax color with the diff background, such as
---`CodeDiffInline__comment_CodeDiffLineDelete`.
local function brighten_inline_comments()
  local comment = vim.api.nvim_get_hl(0, { name = 'CodeDiffComment', link = false })
  for name in pairs(vim.api.nvim_get_hl(0, {})) do
    if name:match('^CodeDiffInline__comment_Code') or name:match('^CodeDiffInline__comment_documentation_Code') then
      local merged = vim.api.nvim_get_hl(0, { name = name, link = false })
      vim.api.nvim_set_hl(0, name, { bg = merged.bg, fg = comment.fg, italic = comment.italic })
    end
  end
end

local function clear_decorated()
  for bufnr in pairs(decorated) do
    if vim.api.nvim_buf_is_valid(bufnr) then vim.api.nvim_buf_clear_namespace(bufnr, ns, 0, -1) end
  end
  decorated = {}
end

return {
  {
    'esmuellert/codediff.nvim',
    cmd = { 'CodeDiff' },
    keys = {
      { '<Leader>v', '', desc = 'CodeDiff' },
      { '<Leader>vv', '<cmd>CodeDiff<cr>', desc = 'Working tree and index' },
      { '<Leader>vs', '<cmd>CodeDiff --staged<cr>', desc = 'Staged changes' },
      { '<Leader>vm', '<cmd>CodeDiff master...<cr>', desc = 'Branch since master' },
      { '<Leader>vl', '<cmd>CodeDiff HEAD~1 HEAD<cr>', desc = 'Last commit' },
      { '<Leader>vh', '<cmd>CodeDiff history<cr>', desc = 'History' },
      { '<Leader>vH', '<cmd>CodeDiff history %<cr>', desc = 'History (current file)' },
    },
    init = function()
      local group = vim.api.nvim_create_augroup('mcf_codediff_comments', { clear = true })
      vim.api.nvim_create_autocmd('User', {
        group = group,
        pattern = 'CodeDiffRender',
        callback = function(event)
          clear_decorated()
          brighten_changed_comments(event.data.original_bufnr)
          brighten_changed_comments(event.data.modified_bufnr)
          brighten_inline_comments()
        end,
      })
      vim.api.nvim_create_autocmd('User', { group = group, pattern = 'CodeDiffClose', callback = clear_decorated })
    end,
    config = function(_, opts)
      require('codediff').setup(opts)
      -- FIX: In the inline layout, CodeDiff colors deleted lines by taking one treesitter capture per
      -- column. Queries such as C's `(comment) @comment @spell` capture a comment twice, and when
      -- `@spell`, which has no style, wins, the comment shows as plain text. Drop the spell captures.
      -- This wraps an internal function, so it may break on a CodeDiff update.
      -- TODO: Remove this wrapper once https://github.com/esmuellert/codediff.nvim/pull/625 is merged,
      -- keeping only the `setup` call (or dropping `config` altogether, since lazy calls `setup` itself).
      local inline = require('codediff.ui.inline')
      local compute_syntax_highlights = inline.compute_syntax_highlights
      ---@diagnostic disable-next-line: duplicate-set-field
      inline.compute_syntax_highlights = function(...)
        local result = compute_syntax_highlights(...)
        for _, highlights in pairs(result) do
          for i = #highlights, 1, -1 do
            local group = highlights[i].hl_group
            if group == '@spell' or group == '@nospell' then table.remove(highlights, i) end
          end
        end
        return result
      end
    end,
    opts = {
      diff = {
        layout = 'inline',
        cycle_hunks_across_files = true,
        compute_moves = true,
      },
      explorer = {
        position = 'bottom',
        view_mode = 'tree',
        line_stats = { enabled = true },
      },
      keymaps = {
        view = {
          toggle_layout = 'gl',
          toggle_stage = '<Leader>gs',
          stage_hunk = '<Leader>ghs',
          unstage_hunk = '<Leader>ghu',
          discard_hunk = '<Leader>ghr',
          toggle_compact = 'gz',
          toggle_explorer = '<Leader>vp',
          focus_explorer = '<Leader>ve',
          next_hunk = { '>', ']c', ']h' },
          prev_hunk = { '<', '[c', '[h' },
        },
      },
    },
  },
}
