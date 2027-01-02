local checkboxes = {
  todo = { raw = '[ ]', rendered = '[ ]', highlight = 'RenderMarkdownError', scope_highlight = nil },
  done = { raw = '[+]', rendered = '[+]', highlight = 'RenderMarkdownInfo', scope_highlight = nil },
  cancelled = { raw = '[-]', rendered = '[-]', highlight = 'RenderMarkdownWarn', scope_highlight = nil },
  moved = { raw = '[~]', rendered = '[~]', highlight = 'RenderMarkdownHint', scope_highlight = nil },
}

-- The plugin renders checkboxes only in list items; this handler covers those without a list marker.
local function parse_bare_checkboxes(ctx)
  local query = vim.treesitter.query.parse('markdown_inline', '(shortcut_link) @link')
  local marks = {}
  for _, node in query:iter_captures(ctx.root, ctx.buf) do
    local row, col, _, end_col = node:range()
    local line = vim.api.nvim_buf_get_lines(ctx.buf, row, row + 1, false)[1]
    local before, raw, after = line:sub(1, col), line:sub(col + 1, end_col), line:sub(end_col + 1, end_col + 1)
    local in_list_item = before:match('^%s*[-*+]%s+$') or before:match('^%s*%d+[.)]%s+$')
    for _, checkbox in pairs(checkboxes) do
      if raw == checkbox.raw and after == ' ' and not in_list_item then
        marks[#marks + 1] = {
          conceal = true,
          start_row = row,
          start_col = col,
          opts = {
            end_row = row,
            end_col = end_col,
            conceal = '',
            virt_text = { { checkbox.rendered, checkbox.highlight } },
            virt_text_pos = 'inline',
          },
        }
      end
    end
  end
  return marks
end

return {
  'MeanderingProgrammer/render-markdown.nvim',
  ft = { 'markdown', 'norg', 'rmd', 'org' },
  opts = {
    file_types = { 'markdown', 'norg', 'rmd', 'org' },
    render_modes = { 'n', 'c', 't', 'i' },
    code = {
      sign = false,
      left_pad = 2,
    },
    heading = {
      sign = false,
      icons = {},
      backgrounds = { 'DiffAdd', 'DiffChange', 'DiffDelete' },
    },
    bullet = {
      icons = { '', '', '', '' },
    },
    checkbox = {
      custom = checkboxes,
    },
    custom_handlers = {
      markdown_inline = { extends = true, parse = parse_bare_checkboxes },
    },
  },
  config = function(_, opts)
    require('render-markdown').setup(opts)
    Snacks.toggle({
      name = 'markdown rendering',
      get = function() return require('render-markdown.state').enabled end,
      set = function(enabled)
        local m = require('render-markdown')
        if enabled then
          m.enable()
        else
          m.disable()
        end
      end,
    }):map('<Leader>um')
  end,
}
