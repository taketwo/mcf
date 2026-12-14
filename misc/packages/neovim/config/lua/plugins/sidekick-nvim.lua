return {
  {
    'taketwo/sidekick.nvim',
    dependencies = {
      {
        'nvim-lualine/lualine.nvim',
        event = 'VeryLazy',
        opts = function(_, opts)
          -- TODO: Unify with copilot lualine status and possibly move to lualine plugin config
          table.insert(opts.sections.lualine_x, 2, {
            function()
              local status = require('sidekick.status').cli()
              return ' ' .. (#status > 1 and #status or '')
            end,
            cond = function() return #require('sidekick.status').cli() > 0 end,
            color = function() return { fg = Snacks.util.color('Debug') } end,
          })
        end,
      },
    },
    opts = {
      cli = {
        mux = {
          backend = vim.env.HERDR_ENV == '1' and 'herdr' or 'tmux',
          -- herdr's "terminal" create mode (the default) spins up a separate
          -- nested herdr session instead of attaching to the current one, so
          -- the agent pane never shows up in the live sidebar (see PR #333
          -- review comments). Use a real split there instead; tmux keeps its
          -- existing embedded-terminal behavior.
          create = vim.env.HERDR_ENV == '1' and 'split' or 'terminal',
          enabled = true,
        },
        tools = {
          claude = { cmd = { 'claude-auto' } },
        },
      },
    },
    config = function(_, opts)
      require('sidekick').setup(opts)
      -- Drop opencode: loading it registers a session backend whose
      -- sessions() runs a blocking `lsof -iTCP` scan that can hang Neovim
      -- when another process has many fds on slow mounts (e.g. bfs over NFS).
      require('sidekick.config').cli.tools.opencode = nil
      Snacks.toggle({
        name = 'Next edit suggestions',
        get = function() return require('sidekick.nes').enabled end,
        set = function(state) require('sidekick.nes').enable(state) end,
      }):map('<leader>uN')
    end,
    keys = {
      -- Next Edit Suggestion keybindings
      {
        '<Tab>',
        function()
          -- If there is a next edit, jump to it; otherwise apply it if any
          if not require('sidekick').nes_jump_or_apply() then
            return '<Tab>' -- fallback to normal tab
          end
        end,
        expr = true,
        desc = 'Go to or apply NES',
      },
      -- CLI keybindings
      { '<Space>', '', mode = { 'n', 'x' }, desc = 'Send to Sidekick' },
      {
        '<Space><Space>',
        function() require('sidekick.cli').send({ msg = '{this}' }) end,
        mode = { 'x', 'n' },
        desc = 'Send this to Sidekick',
      },
      {
        '<Space>c',
        function()
          local prompt = require('mcf.util.prompts').generate_commit()
          local text = require('sidekick.text').to_text(prompt)
          require('sidekick.cli').send({ text = text })
        end,
        desc = 'Commit staged changes with Sidekick',
      },
      {
        '<Space>f',
        function() require('sidekick.cli').send({ msg = '{file}' }) end,
        desc = 'Send file to Sidekick',
      },
      {
        '<Space>s',
        function() require('sidekick.cli').send({ msg = '{selection}' }) end,
        mode = { 'x' },
        desc = 'Send visual selection to Sidekick',
      },
      {
        '<Space>p',
        function() require('sidekick.cli').prompt() end,
        mode = { 'n', 'x' },
        desc = 'Send prompt to Sidekick',
      },
      {
        '<Space>T',
        function() require('sidekick.cli').toggle({ focus = true }) end,
        desc = 'Toggle Sidekick',
      },
      {
        '<Space>S',
        function() require('sidekick.cli').select({ focus = true }) end,
        desc = 'Select Sidekick',
      },
      {
        '<Space>1',
        function() require('sidekick.cli').toggle({ name = 'claude', focus = true }) end,
        desc = 'Toggle Claude Sidekick',
      },
      {
        '<Space>2',
        function() require('sidekick.cli').toggle({ name = 'cursor', focus = true }) end,
        desc = 'Toggle Cursor Sidekick',
      },
      {
        '<Space>3',
        function() require('sidekick.cli').toggle({ name = 'pi', focus = true }) end,
        desc = 'Toggle Pi Sidekick',
      },
    },
  },
}
