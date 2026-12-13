-- Action move_pane { direction = "left" | "right" | "up" | "down" }: move the
-- focused pane. Rotate only when no pane borders it in that direction and its
-- parent split runs across it, which pane.move doesn't offer: re-place it
-- beside its sibling, so top/bottom becomes left/right and back. Everything
-- else, including zoomed and floating panes, goes to the app's own pane.move,
-- which swaps with the neighbor (or shifts a floating pane) and animates.
-- init.lua binds the keys.

-- Per direction: rect index along the move (i) and across it (j), whether the
-- move goes toward the far end (fwd), and the split direction that lays panes
-- out along the move (axis).
local DIRS = {
  left = { i = 1, j = 2, fwd = false, axis = "horizontal" },
  right = { i = 1, j = 2, fwd = true, axis = "horizontal" },
  up = { i = 2, j = 1, fwd = false, axis = "vertical" },
  down = { i = 2, j = 1, fwd = true, axis = "vertical" },
}

-- The splits above block id, innermost first, each with the side the block is
-- on; nil if the tree doesn't hold it.
local function ancestors(node, id)
  if node.block_id == id then
    return {}
  end
  if not node.split then
    return nil
  end
  for _, side in ipairs({ "before", "after" }) do
    local path = ancestors(node.split[side], id)
    if path then
      table.insert(path, { split = node.split, side = side })
      return path
    end
  end
end

-- A pane borders the block toward d exactly when some split above it runs
-- along d with the block on the near side.
local function has_neighbor(path, d)
  local near = d.fwd and "before" or "after"
  for _, a in ipairs(path) do
    if a.split.direction == d.axis and a.side == near then
      return true
    end
  end
  return false
end

local function tiled_root(view)
  for _, win in ipairs(view.windows or {}) do
    if win.window_id == view.active_window_id then
      if win.tiled_zoomed_block_id == nil and win.layers[1] then
        return win.layers[1].layout
      end
      return nil
    end
  end
end

local function leaves(node, out)
  out = out or {}
  if node.block_id then
    table.insert(out, node)
  elseif node.split then
    leaves(node.split.before, out)
    leaves(node.split.after, out)
  end
  return out
end

-- move_block anchors only on a block, so when the sibling is a split, pick its
-- leaf on the far edge toward d, nearest to rect r across the move.
local function edge_leaf(node, r, d)
  local i, j = d.i, d.j
  local c = r[j] + r[j + 2] / 2
  local best, best_edge, best_dist
  for _, n in ipairs(leaves(node)) do
    local q = n.rect
    local edge = d.fwd and -(q[i] + q[i + 2]) or q[i]
    local dist = math.abs(q[j] + q[j + 2] / 2 - c)
    -- Rects are float fractions, so leaves on the same edge can differ by a
    -- rounding step; treat those as tied and let the distance decide.
    local tied = best and math.abs(edge - best_edge) < 1e-9
    if not best or (not tied and edge < best_edge) or (tied and dist < best_dist) then
      best, best_edge, best_dist = n, edge, dist
    end
  end
  return best
end

local function move_pane(ctx, dir)
  local d = DIRS[dir]
  if not d then
    error("move_pane: direction must be left, right, up or down, not " .. tostring(dir))
  end
  local view, err = rex.session.view({})
  if not view then
    -- Rex calls return nil plus a message; only a raised error shows the
    -- action as failed.
    error("move_pane: " .. tostring(err))
  end
  local root = tiled_root(view)
  local path = root and ancestors(root, ctx.block_id)
  local parent = path and path[1]
  if not parent or parent.split.direction == d.axis or has_neighbor(path, d) then
    rex.client.queue("pane.move", { direction = dir })
    return
  end
  local split, side = parent.split, parent.side
  local me, sibling = split[side], split[side == "before" and "after" or "before"]
  local new_side = d.fwd and "after" or "before"
  -- Keep the pane's share when the sibling is one pane. A sibling split can't
  -- be the anchor, so the pane then takes half of its edge leaf.
  local ratio = 0.5
  if sibling.block_id then
    ratio = (side == new_side) and split.ratio or 1 - split.ratio
  end
  local moved, merr = rex.session.move_block({
    block_id = ctx.block_id,
    anchor_block_id = edge_leaf(sibling, me.rect, d).block_id,
    direction = d.axis,
    side = new_side,
    ratio = ratio,
  })
  if not moved then
    error("move_pane: " .. tostring(merr))
  end
end

rex.action({
  name = "move_pane",
  title = "Move Pane or Rotate Split",
  args = { direction = "string" },
  run = function(ctx, args)
    return move_pane(ctx, args.direction)
  end,
})
