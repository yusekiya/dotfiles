-- Run inside `nvim --headless` with the user's config loaded.
-- Writes, for every lazy.nvim plugin, the installed commit and the commit
-- `:Lazy update` would move it to (resolved by lazy.nvim itself, so
-- `version`/`tag`/`branch`/`commit` specs are honored).
local out = assert(os.getenv("NVIM_AUDIT_OUT"), "NVIM_AUDIT_OUT not set")

-- lazy.nvim sets `last_check` only after a successful `git fetch`.
local function fetch_error(p)
  if p._.last_check then
    return nil
  end
  local msgs = {}
  for _, task in ipairs(p._.tasks or {}) do
    if task:has_errors() then
      table.insert(msgs, task.name .. ": " .. vim.trim(task:output(vim.log.levels.ERROR)))
    end
  end
  return #msgs > 0 and table.concat(msgs, "\n") or "git fetch did not complete"
end

local function main()
  local Config = require("lazy.core.config")
  local Git = require("lazy.manage.git")

  local fetch = os.getenv("NVIM_AUDIT_FETCH") == "1"
  if fetch then
    -- Otherwise a headless lazy.nvim prints git errors instead of logging them.
    Config.options.headless.process = false
    require("lazy").check({ wait = true, show = false })
  end

  local plugins = {}
  for name, p in pairs(Config.plugins) do
    local e = {
      name = name,
      dir = p.dir,
      url = p.url,
      installed = p._.installed and true or false,
      is_local = p._.is_local and true or false,
    }
    if e.installed and not e.is_local and p.url then
      e.fetch_error = fetch and fetch_error(p) or nil
      local info = Git.info(p.dir)
      local target = Git.get_target(p)
      e.from = info and info.commit or nil
      e.to = target and target.commit or nil
      e.target_branch = target and target.branch or nil
      e.target_tag = target and target.tag or nil
    end
    table.insert(plugins, e)
  end
  return { lockfile = Config.options.lockfile, plugins = plugins }
end

local ok, res = xpcall(main, debug.traceback)
local f = assert(io.open(out, "w"))
f:write(vim.json.encode(ok and res or { error = res }))
f:close()
