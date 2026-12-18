use horizon_mod_sdk::server::{
    Argument, Args, BlockPos, Player, Registration, ServerMod, players, server_commands, world,
};
use std::collections::{HashMap, HashSet, VecDeque};

/// Extra blocks one break can take when each needs two commands (drops, then remove).
const MAX_CELLS: usize = 31;
/// Extra logs: one command each. A hook may queue 64.
const MAX_LOGS: usize = 63;
/// Neighbour blocks looked at before giving up.
const SEARCH: usize = 600;
/// How deep a tunnel or staircase goes.
const DEPTH: i32 = 6;
/// Operator level the commands run at.
const OP: u8 = 2;

type P = [i32; 3];

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Shape {
    Shapeless,
    Cube,
    Tunnel,
    StairsUp,
    StairsDown,
}

const SHAPES: [Shape; 5] = [Shape::Shapeless, Shape::Cube, Shape::Tunnel, Shape::StairsUp, Shape::StairsDown];

impl Shape {
    fn name(self) -> &'static str {
        match self {
            Shape::Shapeless => "shapeless",
            Shape::Cube => "3x3",
            Shape::Tunnel => "tunnel",
            Shape::StairsUp => "stairs-up",
            Shape::StairsDown => "stairs-down",
        }
    }
    fn parse(text: &str) -> Option<Shape> {
        SHAPES.into_iter().find(|s| s.name() == text)
    }
    fn step(self, by: isize) -> Shape {
        let i = SHAPES.iter().position(|s| *s == self).unwrap_or(0) as isize;
        SHAPES[(i + by).rem_euclid(SHAPES.len() as isize) as usize]
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Class {
    Pickaxe,
    Axe,
    Shovel,
}

impl Class {
    fn tool(self) -> &'static str {
        match self {
            Class::Pickaxe => "#minecraft:pickaxes",
            Class::Axe => "#minecraft:axes",
            Class::Shovel => "#minecraft:shovels",
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Kind {
    Log,
    Ore,
}

/// `minecraft:oak_log[axis=y]` -> `minecraft:oak_log`.
fn block_id(state: &str) -> &str {
    state.split('[').next().unwrap_or(state)
}

/// Logs of one wood are one tree; an ore and its deepslate version are one vein.
fn family(id: &str) -> Option<(Kind, String)> {
    let name = id.strip_prefix("minecraft:").unwrap_or(id);
    for suffix in ["_log", "_wood", "_stem", "_hyphae"] {
        let Some(base) = name.strip_suffix(suffix) else {
            continue;
        };
        let base = base.strip_prefix("stripped_").unwrap_or(base);
        // Pumpkin and melon stems are crops: only the nether's stems are trees.
        if (suffix == "_stem" || suffix == "_hyphae") && base != "crimson" && base != "warped" {
            return None;
        }
        return Some((Kind::Log, base.to_string()));
    }
    if name == "ancient_debris" {
        return Some((Kind::Ore, name.to_string()));
    }
    let base = name.strip_suffix("_ore")?;
    Some((Kind::Ore, base.strip_prefix("deepslate_").unwrap_or(base).to_string()))
}

/// The tool a block is broken with, for the blocks the shapes handle.
fn class_of(id: &str) -> Option<Class> {
    match family(id) {
        Some((Kind::Log, _)) => return Some(Class::Axe),
        Some((Kind::Ore, _)) => return Some(Class::Pickaxe),
        None => {}
    }
    let name = id.strip_prefix("minecraft:")?;
    const SOFT: [&str; 17] = [
        "dirt", "coarse_dirt", "rooted_dirt", "grass_block", "dirt_path", "podzol", "mycelium", "sand",
        "red_sand", "gravel", "clay", "snow_block", "snow", "soul_sand", "soul_soil", "mud", "farmland",
    ];
    const HARD: [&str; 11] = [
        "stone", "deepslate", "andesite", "diorite", "granite", "tuff", "netherrack", "basalt", "calcite",
        "dripstone", "terracotta",
    ];
    if name.ends_with("_planks") {
        Some(Class::Axe)
    } else if HARD.iter().any(|h| name.contains(h)) {
        Some(Class::Pickaxe)
    } else if SOFT.contains(&name) {
        Some(Class::Shovel)
    } else {
        None
    }
}

/// Which way the player is mining: the axis (0 x, 1 y, 2 z) and its sign, from the eyes to the block.
fn facing(px: f64, py: f64, pz: f64, pos: BlockPos) -> (usize, i32) {
    let d = [
        f64::from(pos.x) + 0.5 - px,
        f64::from(pos.y) + 0.5 - (py + 1.62),
        f64::from(pos.z) + 0.5 - pz,
    ];
    let mut axis = 0;
    for i in 1..3 {
        if d[i].abs() > d[axis].abs() {
            axis = i;
        }
    }
    (axis, if d[axis] >= 0.0 { 1 } else { -1 })
}

/// The blocks a shape asks for besides the one broken, nearest first. Nothing for `Shapeless`.
fn cells(shape: Shape, px: f64, py: f64, pz: f64, pos: BlockPos) -> Vec<P> {
    let origin = [pos.x, pos.y, pos.z];
    let (axis, sign) = facing(px, py, pz, pos);
    // The lower of the two rows of a walkable tunnel: the player's feet, or the block's row.
    let feet = py.floor() as i32;
    let low = if pos.y == feet + 1 { feet } else { pos.y };
    let mut out = Vec::new();
    match shape {
        Shape::Shapeless => {}
        Shape::Cube => {
            let (a, b) = match axis {
                0 => (1, 2),
                1 => (0, 2),
                _ => (0, 1),
            };
            for i in -1..=1 {
                for j in -1..=1 {
                    if i == 0 && j == 0 {
                        continue;
                    }
                    let mut p = origin;
                    p[a] += i;
                    p[b] += j;
                    out.push(p);
                }
            }
        }
        Shape::Tunnel | Shape::StairsUp | Shape::StairsDown => {
            if axis == 1 {
                for d in 1..=2 * DEPTH {
                    let mut p = origin;
                    p[1] += sign * d;
                    out.push(p);
                }
            } else {
                let rise = match shape {
                    Shape::StairsUp => 1,
                    Shape::StairsDown => -1,
                    _ => 0,
                };
                for d in 0..=DEPTH {
                    for row in 0..2 {
                        let mut p = origin;
                        p[axis] += sign * d;
                        p[1] = low + rise * d + row;
                        if p != origin {
                            out.push(p);
                        }
                    }
                }
            }
        }
    }
    out
}

/// The blocks joined to `start` (diagonals count) in the same family, nearest first.
fn connected(dimension: &str, start: BlockPos, kind: Kind, base: &str, limit: usize) -> Vec<P> {
    let mut seen: HashSet<P> = HashSet::new();
    let mut queue: VecDeque<P> = VecDeque::new();
    let mut found = Vec::new();
    let mut looked = 0;
    seen.insert([start.x, start.y, start.z]);
    queue.push_back([start.x, start.y, start.z]);
    while let Some([x, y, z]) = queue.pop_front() {
        for dx in -1..=1 {
            for dy in -1..=1 {
                for dz in -1..=1 {
                    let p = [x + dx, y + dy, z + dz];
                    if !seen.insert(p) {
                        continue;
                    }
                    looked += 1;
                    if looked > SEARCH {
                        return found;
                    }
                    let Some(state) = world::get_block(dimension, p[0], p[1], p[2]) else {
                        continue;
                    };
                    if family(block_id(&state)) != Some((kind, base.to_string())) {
                        continue;
                    }
                    found.push(p);
                    if found.len() >= limit {
                        return found;
                    }
                    queue.push_back(p);
                }
            }
        }
    }
    found
}

/// The commands that break the block at `p`. Each only runs while the right tool is in hand.
/// Logs drop as broken; everything else drops through the tool, so Fortune and Silk Touch count.
fn breaking(class: Class, p: P, logs: bool) -> Vec<String> {
    let held = format!("execute if items entity @s weapon.mainhand {} run", class.tool());
    let [x, y, z] = p;
    if logs {
        vec![format!("{held} setblock {x} {y} {z} minecraft:air destroy")]
    } else {
        vec![
            format!("{held} loot spawn {x} {y} {z} mine {x} {y} {z} mainhand"),
            format!("{held} setblock {x} {y} {z} minecraft:air"),
        ]
    }
}

#[derive(Clone, Copy)]
struct State {
    active: bool,
    shape: Shape,
}

struct ShapeMiner {
    players: HashMap<String, State>,
}

impl ServerMod for ShapeMiner {
    fn init() -> Result<(Self, Registration), String> {
        let command = Registration::new().command_with(
            "shapeminer",
            [Argument::word("action").optional(), Argument::word("value").optional()],
        );
        Ok((ShapeMiner { players: HashMap::new() }, command.on_blocks()))
    }

    fn command(&mut self, player: &Player, _name: &str, args: &Args) -> Result<Option<String>, String> {
        let action = args.string("action").unwrap_or("");
        let value = args.string("value");
        let s = self
            .players
            .entry(player.id.clone())
            .or_insert(State { active: false, shape: Shape::Shapeless });
        match action {
            // The keys mod sends these as the key goes down and up: no chat feedback.
            "on" => {
                s.active = true;
                Ok(None)
            }
            "off" => {
                s.active = false;
                Ok(None)
            }
            "toggle" => {
                s.active = !s.active;
                Ok(Some(format!("Shape Miner: {}", if s.active { "on" } else { "off" })))
            }
            "next" | "prev" => {
                s.shape = s.shape.step(if action == "next" { 1 } else { -1 });
                Ok(Some(format!("Shape: {}", s.shape.name())))
            }
            "shape" => match value.and_then(Shape::parse) {
                Some(shape) => {
                    s.shape = shape;
                    Ok(Some(format!("Shape: {}", shape.name())))
                }
                None => Err("Shapes: shapeless, 3x3, tunnel, stairs-up, stairs-down".into()),
            },
            _ => Ok(Some(format!(
                "Shape Miner: {}, shape {}. /shapeminer toggle, next, prev or shape <name>",
                if s.active { "on" } else { "off" },
                s.shape.name()
            ))),
        }
    }

    fn block_broken(&mut self, player: &Player, pos: BlockPos, state: &str) {
        let Some(&State { active, shape }) = self.players.get(&player.id) else {
            return;
        };
        if !active
            || player.game_mode == players::GameMode::Creative
            || player.game_mode == players::GameMode::Spectator
        {
            return;
        }
        let id = block_id(state);
        let Some(class) = class_of(id) else {
            return;
        };
        let logs = shape == Shape::Shapeless && class == Class::Axe;
        let blocks: Vec<P> = if shape == Shape::Shapeless {
            let Some((kind, base)) = family(id) else {
                return;
            };
            connected(&player.dimension, pos, kind, &base, if logs { MAX_LOGS } else { MAX_CELLS })
        } else {
            cells(shape, player.x, player.y, player.z, pos)
                .into_iter()
                .filter(|p| {
                    world::get_block(&player.dimension, p[0], p[1], p[2])
                        .is_some_and(|st| class_of(block_id(&st)) == Some(class))
                })
                .take(MAX_CELLS)
                .collect()
        };
        for p in blocks {
            for line in breaking(class, p, logs) {
                if server_commands::run(&line, Some(player.id.as_str()), OP).is_err() {
                    return;
                }
            }
        }
    }
}

horizon_mod_sdk::export_server_mod!(ShapeMiner);

#[cfg(test)]
mod tests {
    use super::*;

    fn at(x: i32, y: i32, z: i32) -> BlockPos {
        BlockPos { x, y, z }
    }

    #[test]
    fn blocks_belong_to_the_right_tool() {
        assert_eq!(class_of("minecraft:oak_log"), Some(Class::Axe));
        assert_eq!(class_of("minecraft:deepslate_iron_ore"), Some(Class::Pickaxe));
        assert_eq!(class_of("minecraft:cobblestone"), Some(Class::Pickaxe));
        assert_eq!(class_of("minecraft:sandstone"), Some(Class::Pickaxe));
        assert_eq!(class_of("minecraft:sand"), Some(Class::Shovel));
        assert_eq!(class_of("minecraft:pumpkin_stem"), None);
        assert_eq!(class_of("minecraft:bedrock"), None);
        assert_eq!(class_of("minecraft:obsidian"), None);
    }

    #[test]
    fn a_3x3_has_eight_neighbours() {
        // Player south of the block, looking north along z.
        let c = cells(Shape::Cube, 0.5, 64.0, 5.5, at(0, 65, 0));
        assert_eq!(c.len(), 8);
        assert!(c.iter().all(|p| p[2] == 0));
    }

    #[test]
    fn a_tunnel_goes_away_from_the_player() {
        let c = cells(Shape::Tunnel, 0.5, 64.0, 5.5, at(0, 65, 0));
        assert!(c.iter().all(|p| p[2] <= 0 && p[0] == 0));
        assert!(c.iter().any(|p| p[2] == -(DEPTH)));
    }

    #[test]
    fn stairs_climb_or_drop() {
        let up = cells(Shape::StairsUp, 0.5, 64.0, 5.5, at(0, 65, 0));
        let down = cells(Shape::StairsDown, 0.5, 64.0, 5.5, at(0, 65, 0));
        assert!(up.iter().map(|p| p[1]).max() > down.iter().map(|p| p[1]).max());
    }

    #[test]
    fn shapes_cycle() {
        assert_eq!(Shape::Shapeless.step(-1), Shape::StairsDown);
        assert_eq!(Shape::StairsDown.step(1), Shape::Shapeless);
        assert_eq!(Shape::parse("3x3"), Some(Shape::Cube));
    }
}
