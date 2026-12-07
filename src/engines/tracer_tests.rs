//! THE TRACER THROUGH THE ENGINES: its tests that run the reference engine or
//! the kernels, which its own crate cannot (it is below them).

mod block {
    use celeste_core::arith::Fixed;
    /// THE SIGNATURE READS BACK ITS BLOCK: on the start blocks of rooms of
    /// every kind of object (the platforms', a 100% room's), `sig::kinds`
    /// of what `sig::write` writes is the block's cells' kinds, and every
    /// kind occurs (a reader whose cases the blocks skip is unchecked).
    #[test]
    fn the_signature_reads_back_the_blocks_kinds() {
        use crate::settings::{Category, Settings};
        use celeste_engine::shape::{sig, Kind};
        let mut seen = std::collections::BTreeSet::new();
        for s in [
            Settings::default(),
            Settings { room: (6, 0), ..Default::default() },
            Settings { room: (4, 2), ..Default::default() },
            Settings { room: (6, 2), category: Category::Hundred, loading_jank: Some(2), ..Default::default() },
        ] {
            let eng = crate::engines::reference::ReferenceEngine::<Fixed>::new(&s).expect("ref engine");
            let b = eng.initial().expect("the start converts");
            let want: Vec<Kind> = b.cells().iter().map(|c| c.kind()).collect();
            assert_eq!(sig::kinds(b.shape.sig()).as_deref(), Ok(&want[..]), "room {:?}", s.room);
            seen.extend(want.iter().map(|k| format!("{k:?}")));
        }
        assert_eq!(seen.len(), 6, "the kinds the start blocks hold: {seen:?}");
    }

    /// THE POINTER TOPOLOGY IS THE SHAPE'S: room (1,0)'s start with its
    /// `player_spawn`'s `type` pointed at the `player` type table has the
    /// start's signature and hash (the signature names a value cell, not
    /// its target), so its block is FATAL once the start's is made.
    #[test]
    fn a_block_whose_pointers_differ_under_its_shape_hash_is_fatal() {
        use crate::trace::heap::Value;
        let eng = crate::engines::reference::ReferenceEngine::<Fixed>::new(&Default::default()).expect("ref engine");
        let start = eng.start_state();
        let b = crate::engines::reference::to_block(start, eng.room()).expect("the start converts");
        let mut st = start.clone();
        let global = |name: &str| match st.global(name) {
            Some(Value::Table(t)) => *t,
            other => panic!("the global {name} holds {other:?}"),
        };
        let ty = crate::trace::name::Name::of("type");
        let (objects, spawn, player) = (global("objects"), global("player_spawn"), global("player"));
        let items: Vec<_> = st.heap.tables[&objects].arr.iter().filter_map(|v| if let Value::Table(t) = v { Some(*t) } else { None }).collect();
        let obj = *items.iter().find(|o| st.heap.tables[o].hash.get(&ty) == Some(&Value::Table(spawn))).expect("the start holds a player_spawn");
        st.heap.tables.get_mut(&obj).expect("the spawn").hash.insert(ty, Value::Table(player));
        let Err(e) = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| crate::engines::reference::to_block(&st, eng.room()))) else { panic!("a retargeted pointer converted") };
        let msg = e.downcast_ref::<String>().map_or("(not a formatted panic)", |m| m.as_str()).to_string();
        assert!(msg.contains("POINTER TOPOLOGY") && msg.contains(&format!("{:#x}", b.shape_hash())), "{msg}");
    }

    /// A CLOSURE'S CAPTURE IS ITS OWNER, or the block refuses it, naming the
    /// closure (plans/correctness.md C6): room (1,0)'s start converts; with
    /// every captured name rebound to the globals table, the conversion
    /// fails on the first closure it meets.
    #[test]
    fn a_closure_capturing_another_table_than_its_owner_is_refused() {
        use crate::trace::heap::Value;
        let s = crate::settings::Settings::default();
        let eng = crate::engines::reference::ReferenceEngine::<Fixed>::new(&s).expect("ref engine");
        let start = eng.start_state();
        crate::engines::reference::to_block(start, eng.room()).expect("the start converts");
        let mut st = start.clone();
        let rebind: Vec<_> = st.heap.closures.iter().flat_map(|(_, cl)| cl.body.captures.iter().map(|c| (cl.env, *c))).collect();
        assert!(!rebind.is_empty(), "the start's objects hold closures with captures");
        let globals = st.globals;
        for (env, cap) in rebind {
            st.heap.set_local(env, cap, Value::Table(globals));
        }
        let Err(e) = crate::engines::reference::to_block(&st, eng.room()) else { panic!("a capture that is not the owner converted") };
        let e = e.to_string();
        assert!(e.starts_with("closure ") && e.contains("not its owner"), "{e}");
    }
}

mod cart {
    use celeste_core::arith::Fixed;
    use crate::engines::reference::ReferenceEngine;

    /// The dash starts each category allows, through the reference engine
    /// (the kernels trace the same patched source): room (1,0), the player
    /// standing after 40 idle frames, then a dash with up+right, right, up
    /// or no direction held. A forbidden start raises: no successor.
    #[test]
    fn nodiag_and_onlydiag_forbid_exactly_their_dashes() {
        const DASH: u8 = 32;
        const RIGHT: u8 = 2;
        const UP: u8 = 4;
        let starts = [DASH | RIGHT | UP, DASH | RIGHT, DASH | UP, DASH];
        // The cart is read when an engine is built, under its settings.
        let successors = |s: crate::settings::Settings| -> Vec<usize> {
            let mut eng = ReferenceEngine::<Fixed>::new(&s).expect("engine");
            let mut row = eng.initial().expect("initial");
            for _ in 0..40 {
                row = eng.step_one(&row, 0).expect("idle frame");
            }
            starts.iter().map(|&b| eng.step(&row, b).expect("dash frame").len()).collect()
        };
        use crate::settings::{Category, Settings};
        assert_eq!(successors(Settings::default()), [1, 1, 1, 1], "any%: every dash start");
        assert_eq!(successors(Settings { category: Category::Nodiag, ..Default::default() }), [0, 1, 1, 1], "nodiag: all but the diagonal");
        assert_eq!(successors(Settings { category: Category::Onlydiag, ..Default::default() }), [1, 0, 0, 0], "onlydiag: the diagonal only");
    }
}

mod widen {
    use celeste_core::pico8_num::Pico8Num as P8;
    use celeste_engine::widening::{Level, Slot, Stored, TABLE};
    use crate::trace::domain::{Domain, Symbolic};
    use crate::trace::heap::Value;
    use crate::trace::iface::{self, Path, Step};
    use crate::trace::state::State;
    use crate::trace::widen::*;
    use crate::transpile::graph::Op;
    use crate::trace::cart;
    use crate::trace::interp::Interp;
    use crate::trace::frame::trace_frame;
    use crate::transpile::eval::{Lanes, Val};
    use std::collections::HashMap;

    fn canonical(st: &State<Symbolic<P8>>, p: &Path) -> Option<Val<P8>> {
        for e in Level::EXACT.entries() {
            for paths in entry_paths(st, e) {
                for (s, q) in e.slots.iter().zip(paths) {
                    match s.stored {
                        Stored::Num(k) if &q == p => return Some(Val::exact_num(P8::from_raw(k))),
                        Stored::Bool(b) if &q == p => return Some(Val::Bool(Some(b))),
                        _ => {}
                    }
                }
            }
        }
        None
    }

    /// THE DEAD FIELDS are unread: the slots the table stores as a constant
    /// (`Stored::Num`/`Bool`: the timers, the key's sprite, the sound timers,
    /// the screen shake) traced as free input cells, every other slot
    /// concrete, are read by no stored field outside them, no guard, error
    /// or raise - so the stored constant loses nothing (an EXACT
    /// canonicalization). The one read is an error's OVERFLOW check of their
    /// own arithmetic (`minutes + 1`), which holds at the stored constants.
    /// Every frame of three routes, which between them set every dead slot:
    /// room (4,0)'s 100% route (the player runs, dashes, takes the key and
    /// opens the chest with it), room (6,2)'s (the fly fruit takes off at
    /// the dash and counts its sound delay down) and room (5,2)'s (the big
    /// chest shakes the screen, the orb sets the music timer).
    #[test]
    fn dead_fields_are_unread() {
        let dead = |s: &Slot| matches!(s.stored, Stored::Num(_) | Stored::Bool(_));
        // Per dead slot (its entry and field), the frames traced with it.
        let mut seen: std::collections::BTreeMap<String, usize> = Default::default();
        let mut overflow_checks = 0;
        let routes: [((i16, i16), &str, &dyn Fn(&State<Symbolic<P8>>, &Symbolic<P8>) -> bool); 3] = [
            ((4, 0), "tas/room_4_0_hundred_frame_152.txt", &|st, d| matches!(iface::get(st, &[iface::key("has_key")]), Some(Value::Bool(b)) if d.decide(&b) == Some(true))),
            ((6, 2), "tas/room_6_2_hundred_frame_93.txt", &|st, d| objects_of_type(st, "fly_fruit").iter().any(|f| matches!(iface::get(st, &field(f, &["fly"])), Some(Value::Bool(b)) if d.decide(&b) == Some(true)))),
            ((5, 2), "tas/room_5_2_exit_frame_150.txt", &|st, d| matches!(iface::get(st, &[iface::key("music_timer")]), Some(Value::Num(n)) if d.as_const(&n).is_some_and(|v| v > P8::from_i16(0)))),
        ];
        for (room, file, happened) in routes {
            let s = crate::settings::Settings { room, ..Default::default() };
            let chunks = cart::Chunks::parse(&s).expect("chunks");
            let frame = chunks.frame;
            let mut it: Interp<Symbolic<P8>> = Interp::new(Symbolic::default());
            let mut st = cart::boot(&mut it, &chunks, s.room).expect("boot");
            let route = crate::concrete::read_inputs(file).expect("the route");
            let mut event = false;
            for &byte in &route {
                let roots = slots_where(&st, Level::EXACT, dead);
                for e in Level::EXACT.entries() {
                    for paths in entry_paths(&st, e) {
                        for (sl, p) in e.slots.iter().zip(paths) {
                            if dead(sl) && roots.contains(&p) {
                                *seen.entry(format!("{}: {}", e.name, sl.field.join("."))).or_default() += 1;
                            }
                        }
                    }
                }
                let f = trace_frame(&mut it, &chunks, st.clone(), &crate::trace::frame::TraceSpec { roots: &roots, concrete: true, ..Default::default() }).expect("trace");
                // Everything a successor depends on, decided as far as the
                // interval fold can (a guard re-merged after a branch on `frames`,
                // `c or not c`, folded to true as it was built: `Graph::fold`).
                let mut roots_in = vec![f.raise];
                let mut what = vec!["the raise".to_string()];
                for (k, o) in f.outs.iter().enumerate() {
                    roots_in.extend([o.guard, o.error]);
                    what.extend([format!("outcome {k}'s guard"), format!("outcome {k}'s error")]);
                    // The dead slots as the outcome names them (objects move in
                    // `objects` when one before them is destroyed).
                    let dead_out = slots_where(&o.st, Level::EXACT, dead);
                    for (p, n, _) in &o.fields {
                        if !dead_out.contains(p) {
                            roots_in.push(*n);
                            what.push(iface::show(p));
                        }
                    }
                }
                let (g, map) = crate::transpile::eval::fold(&it.d.graph, &roots_in, None);
                // Every input cell is a dead slot's; at its stored constant.
                let stored: HashMap<u32, Val<P8>> = f
                    .iface
                    .slots
                    .iter()
                    .enumerate()
                    .map(|(i, p)| (i as u32, canonical(&st, p).unwrap_or_else(|| panic!("{} is no dead slot", iface::show(p)))))
                    .collect();
                let at_stored = crate::transpile::eval::eval(&g, &stored, Lanes::Over, None);
                for (r, w) in roots_in.iter().zip(&what) {
                    // Down to the cells, but not through an overflow check, which
                    // must hold at the stored constants instead.
                    let mut seen_node = vec![false; g.len()];
                    let mut stack = vec![map[*r as usize]];
                    while let Some(n) = stack.pop() {
                        if std::mem::replace(&mut seen_node[n as usize], true) {
                            continue;
                        }
                        match g.get(n).op {
                            Op::Cell(_) => panic!("room {room:?}: {w} reads a dead field"),
                            Op::NoWrap => {
                                assert_eq!(at_stored[n as usize], Val::Bool(Some(true)), "room {room:?}: {w}: an overflow check fails at the stored constants");
                                overflow_checks += 1;
                            }
                            _ => stack.extend(g.get(n).args.iter().copied()),
                        }
                    }
                }
                for b in 0..6 {
                    let v = it.d.boolean(byte >> b & 1 == 1);
                    iface::set(&mut st, &[iface::key(crate::trace::game::BUTTONS), Step::Idx(b)], Value::Bool(v)).expect("a button");
                }
                // Until an `rnd` makes the concrete frame two (room (4,0): the
                // chest's, once the key is taken and the chest opened).
                let Ok(next) = cart::run_one(&mut it, frame, st) else { break };
                st = next;
                event |= happened(&st, &it.d);
            }
            assert!(event, "room {room:?}: the route never did what it is here for");
        }
        // Every dead slot of the table, traced on many frames.
        for e in TABLE.iter() {
            for sl in e.slots.iter().filter(|sl| dead(sl)) {
                let name = format!("{}: {}", e.name, sl.field.join("."));
                assert!(seen.get(&name).is_some_and(|&n| n > 40), "{name}: traced on {:?} frames", seen.get(&name));
            }
        }
        assert!(overflow_checks > 0, "the timers' own arithmetic is checked");
    }
}

mod walk {
    /// THE WALK IS THE SAME ON ANY NUMBER OF WORKERS (`--threads`): room
    /// (1,0)'s walk on 1 worker and on 8 reaches the same lattice, the same
    /// representatives (each shape's constants; per node its input shape,
    /// slots, cells and bounds) and the same start, and its kernel set -
    /// built without the cache, which would skip the walk - the same text
    /// and key layouts. What the walk's rounds and the build's pools hand
    /// out is merged by index (`par::Pool`), and each job traces in a fresh
    /// arena.
    #[test]
    #[ignore = "slow, ./check.sh t2 runs it: room (1,0)'s walk and kernel build at 1 and 8 workers, ~40 s"]
    fn the_walk_and_its_kernels_are_the_same_on_one_worker_and_eight() {
        let at = |threads: usize| {
            let s = crate::settings::Settings { threads: Some(threads), ..Default::default() };
            let run = crate::settings::Run::new(&s, crate::abstraction::Level::parse("r0sx").expect("level"));
            let start = crate::trace::start::Start::<celeste_core::arith::Fixed>::of(&run).expect("the start");
            let lw = crate::trace::walk::room_constant_lattice(&crate::trace::walk::Walk { start: &start, threads, only: None }).unwrap_or_else(|e| panic!("{e:#}"));
            let reps: std::collections::BTreeMap<_, _> = lw.reps.iter().map(|(k, st)| (*k, crate::trace::shapes::field_constants(st, &lw.tracer.it.d, &run.level).expect("constants"))).collect();
            let nodes: Vec<_> = lw
                .frames
                .iter()
                .map(|(node, f)| (*node, f.frame.in_rt2.shape_hash(), f.frame.iface.slots.clone(), f.frame.in_cells.clone(), f.bounds.clone(), f.frame.outs.len(), f.frame.fork_ways.clone()))
                .collect();
            let kernels = crate::compiled::asm_kernel::Registry::<celeste_core::arith::Fixed>::build_with(&run, None).unwrap_or_else(|e| panic!("{e:#}"));
            ((lw.lattice, reps, nodes, lw.start_key, lw.start_ivals, lw.ival_extra), (kernels.len(), kernels.text_digest(), kernels.key_layouts()))
        };
        let (one, eight) = (at(1), at(8));
        assert!(one.0 .2.len() > 100, "the walk reached {} (shape, region) nodes", one.0 .2.len());
        assert!(one.0 .0 == eight.0 .0, "the lattice differs at 1 and 8 workers");
        assert!(one.0 .1 == eight.0 .1, "the representatives' constants differ");
        assert!(one.0 .2 == eight.0 .2, "a node's input shape, slots, cells, bounds or outcomes differ");
        assert!(one.0 .3 == eight.0 .3 && one.0 .4 == eight.0 .4 && one.0 .5 == eight.0 .5, "the start differs");
        assert_eq!((one.1 .0, one.1 .1), (eight.1 .0, eight.1 .1), "the kernel sets' sizes and texts");
        assert!(one.1 .2 == eight.1 .2, "the kernels' key layouts differ");
    }
}
