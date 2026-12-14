-- filter which-key warnings
local orig_notify = vim.notify
vim.notify = function(msg, level, opts)
  if msg:match("which%-key") and level == vim.log.levels.WARN then
    return
  end
  orig_notify(msg, level, opts)
end

require('hula.plugins')
require("hula.key-mapping")

if vim.env.TMUX then
  vim.api.nvim_create_autocmd("TextYankPost", {
    group = vim.api.nvim_create_augroup("TmuxYank", { clear = true }),
    desc = "Copy Neovim yanks to the tmux paste buffer",
    callback = function()
      local event = vim.v.event
      if event.operator ~= "y" or event.regname == "_" then
        return
      end

      local text = table.concat(event.regcontents, "\n")
      if event.regtype == "V" then
        text = text .. "\n"
      end

      local output = vim.fn.system({ "tmux", "load-buffer", "-" }, text)
      if vim.v.shell_error ~= 0 then
        vim.notify("tmux load-buffer failed: " .. vim.trim(output), vim.log.levels.WARN)
      end
    end,
  })
end
