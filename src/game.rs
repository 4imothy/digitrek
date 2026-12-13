// SPDX-License-Identifier: MIT

use crate::*;
use bevy::{
    input::{
        ButtonState,
        keyboard::{Key, KeyboardInput},
    },
    prelude::*,
    render::render_resource::PrimitiveTopology,
    text::TextLayoutInfo,
};
use rand::{self, distr::Distribution};
use std::{
    f32::consts::{FRAC_PI_2, PI, TAU},
    sync::Arc,
};

pub fn setup(
    mut commands: Commands,
    mut meshes: ResMut<Assets<Mesh>>,
    mut materials: ResMut<Assets<ColorMaterial>>,
    mut shape_materials: ResMut<Assets<ShapeMaterial>>,
    mut vtime: ResMut<Time<Virtual>>,
    mut audio: ResMut<Assets<AudioSource>>,
    mut keyboard_input: ResMut<Messages<KeyboardInput>>,
    app_font: Res<AppFont>,
    palette: Res<ColorPalette>,
    config: Res<Config>,
    camera: Single<&Transform, With<Camera2d>>,
) {
    keyboard_input.clear();
    vtime.set_relative_speed(TIME_MULTIPLIER);
    let origin = camera.translation.xy();
    commands
        .spawn((
            Transform {
                translation: origin.extend(PLAYER_Z_INDEX),
                rotation: Quat::from_rotation_z(PI),
                ..default()
            },
            Visibility::Inherited,
            Player {
                selected: None,
                selection_active: false,
                velocity: Vec2::ZERO,
            },
        ))
        .with_children(|cmds| {
            cmds.spawn((
                Mesh2d(meshes.add(Rectangle::from_length(shape_mesh_size(PLAYER_RADIUS)))),
                MeshMaterial2d(shape_materials.add(ShapeMaterial::sector(
                    palette.player,
                    PLAYER_RADIUS,
                    PLAYER_HALF_ANGLE,
                ))),
                Transform::from_xyz(0., -PLAYER_RADIUS / 2., 0.),
            ));
            cmds.spawn((
                Transform::from_xyz(0., 0., 0.),
                Visibility::Inherited,
                PlayerLauncher,
            ))
            .with_children(|c| {
                c.spawn((
                    Mesh2d(meshes.add(Circle::new(PLAYER_NOTCH_RADIUS))),
                    MeshMaterial2d(materials.add(palette.projectile)),
                    Transform::from_xyz(0., PLAYER_RING_RADIUS, 1.),
                    LauncherNotch,
                ));
            });
            cmds.spawn((
                Mesh2d(meshes.add(Annulus::new(
                    PLAYER_RING_RADIUS - PLAYER_RING_THICKNESS / 2.,
                    PLAYER_RING_RADIUS + PLAYER_RING_THICKNESS / 2.,
                ))),
                MeshMaterial2d(materials.add(palette.launcher)),
                Transform::from_xyz(0., 0., 0.5),
            ));
            cmds.spawn((
                LauncherRing,
                Mesh2d(meshes.add(launcher_ring_mesh(
                    PLAYER_RING_RADIUS - PLAYER_RING_THICKNESS / 2.,
                    PLAYER_RING_RADIUS + PLAYER_RING_THICKNESS / 2.,
                    0.,
                ))),
                MeshMaterial2d(materials.add(palette.glow)),
                Transform::from_xyz(0., 0., 0.6),
                Visibility::Hidden,
            ));
            let engine_mesh = meshes.add(Rectangle::new(PLAYER_ENGINE_WIDTH, PLAYER_ENGINE_LENGTH));
            let engine_glow_mesh =
                meshes.add(CircularSector::new(PLAYER_ENGINE_GLOW_RADIUS, FRAC_PI_2));
            let engine_mat = materials.add(palette.launcher);
            let engine_glow_mat = materials.add(palette.glow);
            for (sign, left) in [(1., true), (-1., false)] {
                cmds.spawn((
                    Mesh2d(engine_mesh.clone()),
                    MeshMaterial2d(engine_mat.clone()),
                    Transform {
                        translation: Vec3::new(
                            sign * PLAYER_ENGINE_OFFSET_X,
                            PLAYER_ENGINE_OFFSET_Y,
                            -1.,
                        ),
                        rotation: Quat::from_rotation_z(-sign * PLAYER_ENGINE_ANGLE),
                        ..default()
                    },
                    Visibility::Inherited,
                ))
                .with_children(|e| {
                    e.spawn((
                        Mesh2d(engine_glow_mesh.clone()),
                        MeshMaterial2d(engine_glow_mat.clone()),
                        Transform::from_xyz(0., PLAYER_ENGINE_LENGTH / 2., 3.),
                        Visibility::Hidden,
                        EngineGlow { left },
                    ));
                });
            }
            cmds.spawn((
                Transform::from_xyz(0., 0., 0.),
                Visibility::Hidden,
                SelectionArrowPivot,
            ))
            .with_children(|c| {
                c.spawn((
                    Mesh2d(meshes.add(Triangle2d::new(
                        Vec2::new(0., SELECTION_ARROW_HALF_HEIGHT),
                        Vec2::new(-SELECTION_ARROW_HALF_WIDTH, -SELECTION_ARROW_HALF_HEIGHT),
                        Vec2::new(SELECTION_ARROW_HALF_WIDTH, -SELECTION_ARROW_HALF_HEIGHT),
                    ))),
                    MeshMaterial2d(materials.add(palette.indicator)),
                    Transform::from_xyz(0., SELECTION_ARROW_RADIUS, 0.5),
                ));
            });
            if SHOW_LOCAL_POINTS {
                let circle = Circle::new(10.);
                let circle_mesh = meshes.add(Mesh::from(circle));
                let circle_material = materials.add(Color::WHITE);
                for p in PLAYER_LOCAL_TRIANGLE {
                    cmds.spawn((
                        Mesh2d(circle_mesh.clone()),
                        MeshMaterial2d(circle_material.clone()),
                        Transform::from_xyz(p.x, p.y, PLAYER_Z_INDEX),
                    ));
                }
            }
        });

    commands
        .spawn((
            Indicator,
            Mesh2d(meshes.add(Annulus::new(
                INDICATOR_RADIUS - INDICATOR_THICKNESS / 2.,
                INDICATOR_RADIUS + INDICATOR_THICKNESS / 2.,
            ))),
            MeshMaterial2d(materials.add(palette.indicator)),
            Transform::from_xyz(0., 0., INDICATOR_Z_INDEX),
            Visibility::Hidden,
        ))
        .with_children(|c| {
            let h = meshes.add(Rectangle::new(
                INDICATOR_LONG_RECTANGLE_LENGTH,
                INDICATOR_THICKNESS,
            ));
            let v = meshes.add(Rectangle::new(
                INDICATOR_THICKNESS,
                INDICATOR_LONG_RECTANGLE_LENGTH,
            ));
            let mat = materials.add(palette.indicator);
            for (m, x, y) in [
                (h.clone(), -INDICATOR_RADIUS, 0.),
                (h, INDICATOR_RADIUS, 0.),
                (v.clone(), 0., INDICATOR_RADIUS),
                (v, 0., -INDICATOR_RADIUS),
            ] {
                c.spawn((
                    Mesh2d(m),
                    MeshMaterial2d(mat.clone()),
                    Transform::from_xyz(x, y, PLAYER_Z_INDEX),
                ));
            }
        });

    commands.spawn((
        Node {
            position_type: PositionType::Absolute,
            top: Val::Px(SCORE_TEXT_PADDING),
            left: Val::Px(SCORE_TEXT_PADDING),
            ..default()
        },
        Text::new("0"),
        text_font(&app_font.0),
        Stats {
            score: 0,
            running: true,
            correct_keys: 0,
            wrong_keys: 0,
            defeated: 0,
            prev_high_score: config.high_score,
            cause: None,
        },
    ));
    commands.insert_resource(Fuel(0.));
    commands.insert_resource(Spawner {
        foe_dist: WeightedIndex::new(PHASE_WEIGHTS[0]).unwrap(),
        foe_delay: FIRST_FOE_SPAWN_DELAY,
        foe_delay_mu: 0.,
        next_side: 0,
        lull: 0.,
    });
    commands.insert_resource(AudioAssets {
        unmatched_keypress: audio.add(AudioSource {
            bytes: Arc::from(*include_bytes!("../assets/miss.ogg")),
        }),
        explosion: audio.add(AudioSource {
            bytes: Arc::from(*include_bytes!("../assets/boom.ogg")),
        }),
        foe_launch: audio.add(AudioSource {
            bytes: Arc::from(*include_bytes!("../assets/launch.ogg")),
        }),
        end: audio.add(AudioSource {
            bytes: Arc::from(*include_bytes!("../assets/end.ogg")),
        }),
    });
    let [tri, rho, pent, hex] = palette.shape_colors();
    commands.insert_resource(ShapeAssets {
        mesh: meshes.add(Rectangle::from_length(shape_mesh_size(FOE_SIZE))),
        materials: [
            ShapeMaterial::polygon(tri, &TRIANGLE_LOCAL_POINTS),
            ShapeMaterial::polygon(rho, &RHOMBUS_LOCAL_POINTS),
            ShapeMaterial::polygon(pent, &*PENTAGON_LOCAL_POINTS),
            ShapeMaterial::polygon(hex, &*HEXAGON_LOCAL_POINTS),
        ]
        .map(|m| shape_materials.add(m)),
    });
    commands.insert_resource(ExplosionAssets {
        meshes: std::array::from_fn(|i| {
            let t = i as f32 / 4.;
            meshes.add(Circle::new(
                EXPLOSION_PARTICLE_RADIUS_LOWER
                    + t * (EXPLOSION_PARTICLE_RADIUS_UPPER - EXPLOSION_PARTICLE_RADIUS_LOWER),
            ))
        }),
    });
    commands.insert_resource(Clock(0.));
}

pub fn default_state(mut next_screen: ResMut<NextState<GameScreen>>) {
    next_screen.set(GameScreen::default());
}

impl Shape {
    pub const fn id(&self) -> usize {
        match self {
            Shape::Triangle => 0,
            Shape::Rhombus => 1,
            Shape::Pentagon => 2,
            Shape::Hexagon => 3,
        }
    }

    pub fn local_points(&self) -> &[Vec3] {
        match self {
            Shape::Triangle => &TRIANGLE_LOCAL_POINTS,
            Shape::Rhombus => &RHOMBUS_LOCAL_POINTS,
            Shape::Pentagon => &*PENTAGON_LOCAL_POINTS,
            Shape::Hexagon => &*HEXAGON_LOCAL_POINTS,
        }
    }
}

pub fn update_clock(mut clock: ResMut<Clock>, time: Res<Time<Fixed>>) {
    clock.0 += time.delta_secs();
}

pub fn foe_points(query: Query<(Entity, &Foe, &Transform)>, mut cache: ResMut<FoePointsCache>) {
    cache.0.clear();
    for (entity, foe, transform) in &query {
        cache
            .0
            .insert(entity, FoePoints::compute(foe.shape, transform));
    }
}

fn explosion_in_viewport(
    pos: Vec3,
    viewport_width: f32,
    center: Vec2,
    msg: &mut MessageWriter<GameMsg>,
    audio: &mut MessageWriter<AudioMsg>,
) {
    if in_viewport(pos, viewport_width, Vec2::ZERO, center) {
        msg.write(GameMsg::Explosion(pos.xy()));
        audio.write(AudioMsg::Explosion);
    }
}

impl Foe {
    pub fn add_collision(&mut self, collision_normal: Vec2) {
        self.knockback = Some(collision_normal * self.mov_speed() * KNOCKBACK_MULTIPLIER);
    }

    pub fn collision(
        &mut self,
        msg: &mut MessageWriter<GameMsg>,
        audio: &mut MessageWriter<AudioMsg>,
        entity: Entity,
        pos: Vec3,
        normal: Vec2,
        viewport_width: f32,
        center: Vec2,
    ) {
        self.colliding = true;
        self.skipped += 1;
        if self.cleared + self.skipped >= self.orig_len {
            explosion_in_viewport(pos, viewport_width, center, msg, audio);
            msg.write(GameMsg::Despawn(entity));
        } else {
            self.add_collision(normal);
        }
    }

    pub fn mov_speed(&self) -> f32 {
        SHAPE_MOV_SPEEDS[self.shape.id()]
    }

    pub fn rot_speed(&self) -> f32 {
        SHAPE_ROT_SPEEDS[self.shape.id()]
    }

    pub fn num_points(&self) -> usize {
        self.shape.id() + 3
    }

    pub fn keys_to_type(&self) -> usize {
        self.orig_len.saturating_sub(self.next_index + self.skipped)
    }

    pub fn keys_not_hit(&self) -> usize {
        self.orig_len.saturating_sub(self.cleared + self.skipped)
    }
}

impl Stats {
    pub fn show(&self, text: &mut Text) {
        **text = format!("{}", self.score);
    }
    pub fn inc_score(&mut self, dif: usize) {
        if self.running {
            self.score += dif;
        }
    }
    pub fn count_key(&mut self) {
        self.correct_keys += 1;
    }
    pub fn miss_key(&mut self) {
        self.wrong_keys += 1;
    }
    pub fn update_high_score(&self, config: &mut ResMut<Config>) {
        if self.score > config.high_score {
            config.high_score = self.score;
        }
    }
}

impl FoePoints {
    fn as_slice(&self) -> &[Vec3] {
        &self.data[..self.len]
    }

    fn compute(shape: Shape, transform: &Transform) -> Self {
        let local_points = shape.local_points();
        let mut data = [Vec3::ZERO; FOE_MAX_SIDES];
        for (i, p) in local_points.iter().enumerate() {
            data[i] = transform.transform_point(*p);
        }
        Self {
            data,
            len: local_points.len(),
        }
    }
}

pub fn keypress(
    mut msg: MessageWriter<GameMsg>,
    mut audio: MessageWriter<AudioMsg>,
    mut keyboard_input: MessageReader<KeyboardInput>,
    player: Single<(&mut Player, &Transform), Without<PlayerLauncher>>,
    launcher: Single<&mut Transform, (With<PlayerLauncher>, Without<Player>)>,
    indicator: Single<Entity, (With<Indicator>, Without<Player>)>,
    arrow_pivot: Single<Entity, (With<SelectionArrowPivot>, Without<Player>)>,
    mut foe_query: Query<
        (Entity, &mut Foe, &mut Transform),
        (Without<Player>, Without<Indicator>, Without<PlayerLauncher>),
    >,
    time: ResMut<Time<Virtual>>,
    mut stats: Single<&mut Stats>,
    mut fuel: ResMut<Fuel>,
    config: Res<Config>,
) {
    let (mut player, player_transform) = player.into_inner();
    if !stats.running {
        keyboard_input.clear();
        return;
    }
    let mut launcher_transform = launcher.into_inner();

    for key in keyboard_input.read() {
        if key.state != ButtonState::Pressed {
            continue;
        }
        if time.is_paused() {
            continue;
        }
        if key.key_code == config.rotate_left || key.key_code == config.rotate_right {
            continue;
        }
        if config.is_deselect(key.key_code) {
            msg.write(GameMsg::Invisible(*indicator));
            msg.write(GameMsg::Invisible(*arrow_pivot));
            player.selection_active = false;
            if let Some(selected) = player.selected {
                msg.write(GameMsg::DeSelect(selected));
            }
            player.selected = None;
            continue;
        }
        if let Key::Character(str) = &key.logical_key
            && let Some(key) = str.chars().next().map(|c| c.to_ascii_lowercase())
        {
            let mut found_selected = false;
            if let Some(selected) = player.selected
                && let Ok((selected_entity, mut selected_foe, selected_transform)) =
                    foe_query.get_mut(selected)
            {
                found_selected = true;
                if key == selected_foe.keys[selected_foe.next_index] {
                    point_launcher(
                        player_transform,
                        &mut launcher_transform,
                        &selected_transform,
                    );
                    fuel.0 = (fuel.0 + FUEL_PER_KEY).min(1.);
                    stats.count_key();
                    selected_foe.next_index += 1;
                    msg.write(GameMsg::Projectile(
                        selected_entity,
                        projectile_spawn_location(player_transform, &launcher_transform),
                    ));
                    if selected_foe.keys_to_type() == 0 {
                        msg.write(GameMsg::Invisible(*indicator));
                        msg.write(GameMsg::Invisible(*arrow_pivot));
                        player.selection_active = false;
                        msg.write(GameMsg::DeSelect(selected));
                        player.selected = None;
                    }
                } else {
                    stats.miss_key();
                    audio.write(AudioMsg::UnmatchedKeypress);
                }
            }
            if !found_selected {
                player.selected = None;
                let mut closest_distance = f32::MAX;
                let mut closest_entity = None;
                let mut closest_foe = None;
                let mut closest_foe_transform = None;

                for (entity, foe, foe_transform) in foe_query.iter_mut() {
                    if foe.next_index < foe.orig_len
                        && foe.entered_viewport
                        && key == foe.keys[foe.next_index]
                    {
                        let distance = player_transform
                            .translation
                            .distance(foe_transform.translation);
                        if distance < closest_distance {
                            closest_distance = distance;
                            closest_entity = Some(entity);
                            closest_foe = Some(foe);
                            closest_foe_transform = Some(foe_transform);
                        }
                    }
                }

                if let Some(e) = closest_entity {
                    let mut ce = closest_foe.unwrap();
                    let ct = closest_foe_transform.unwrap();
                    if ce.keys_to_type() > 1 {
                        player.selected = closest_entity;
                        msg.write(GameMsg::Select(e));
                        msg.write(GameMsg::SelectPulse(ct.translation.xy()));
                    }
                    point_launcher(player_transform, &mut launcher_transform, &ct);

                    fuel.0 = (fuel.0 + FUEL_PER_KEY).min(1.);
                    stats.count_key();
                    ce.next_index += 1;
                    msg.write(GameMsg::Projectile(
                        e,
                        projectile_spawn_location(player_transform, &launcher_transform),
                    ));
                } else {
                    stats.miss_key();
                    audio.write(AudioMsg::UnmatchedKeypress);
                }
                if player.selected.is_none() {
                    msg.write(GameMsg::Invisible(*indicator));
                    msg.write(GameMsg::Invisible(*arrow_pivot));
                    player.selection_active = false;
                }
            }
        }
    }
}

fn projectile_spawn_location(player_trans: &Transform, launcher_trans: &Transform) -> Vec3 {
    player_trans
        .transform_point(launcher_trans.transform_point(Vec3::new(0., PLAYER_RING_RADIUS, 0.)))
        .with_z(EXPLOSION_Z_INDEX)
}

pub fn player_movement(
    time: Res<Time<Virtual>>,
    keys: Res<ButtonInput<KeyCode>>,
    config: Res<Config>,
    mut fuel: ResMut<Fuel>,
    player: Single<(&mut Transform, &mut Player)>,
    stats: Single<&Stats>,
    mut glows: Query<(&EngineGlow, &mut Visibility), With<EngineGlow>>,
) {
    let (mut transform, mut player) = player.into_inner();
    let dt = time.delta_secs();
    let has_fuel = fuel.0 > 0. || INVINCIBLE;
    let active = stats.running && !time.is_paused() && has_fuel;

    let left = active && config.left_thruster(&keys);
    let right = active && config.right_thruster(&keys);

    let mut thrust = 0.;
    let mut spin = 0.;
    for (on, dir) in [(left, -1.), (right, 1.)] {
        if on {
            thrust += 1.;
            spin += dir;
        }
    }

    if thrust > 0. {
        let forward = (transform.rotation * Vec3::NEG_Y).xy();
        player.velocity += forward * PLAYER_THRUST / 2. * thrust * dt;
        transform.rotation *= Quat::from_rotation_z(spin * PLAYER_ROTATION_SPEED * dt);
        fuel.0 = (fuel.0 - FUEL_DRAIN_RATE / 2. * thrust * dt).max(0.);
    }

    player.velocity *= (1. - PLAYER_DRAG * dt).max(0.);
    if player.velocity.length_squared() < PLAYER_STOP_SPEED * PLAYER_STOP_SPEED {
        player.velocity = Vec2::ZERO;
    }
    transform.translation += player.velocity.extend(0.) * dt;

    for (glow, mut vis) in &mut glows {
        let want = if glow.left && left || !glow.left && right {
            Visibility::Visible
        } else {
            Visibility::Hidden
        };
        if *vis != want {
            *vis = want;
        }
    }
}

pub fn summoner(
    time: Res<Time<Virtual>>,
    mut query: Query<(
        Entity,
        &mut Foe,
        &mut Summoner,
        &Transform,
        Option<&Children>,
    )>,
    mut launcher_query: Query<(&Transform, &mut FoeLauncher)>,
    mut msg: MessageWriter<GameMsg>,
    mut audio: MessageWriter<AudioMsg>,
    player: Single<&Transform, (With<Player>, Without<Foe>)>,
    window: Single<&Window>,
) {
    let dt = time.delta_secs();
    let mut rng = rand::rng();
    let player_pos = player.translation.xy();
    let vw = viewport_width(&window);

    for (ent, mut foe, mut summoner, transform, children) in &mut query {
        summoner.since += dt;
        if summoner.since >= summoner.delay {
            let direction = player.translation - transform.translation;
            let angle = direction.y.atan2(direction.x) - FRAC_PI_2;

            let spawn_pos = children
                .and_then(|ch| ch.iter().find_map(|c| launcher_query.get(c).ok()))
                .map(|(launcher_t, _)| {
                    let tip_local = Vec3::new(PENTAGON_LAUNCHER_LENGTH, 0., 0.);
                    transform
                        .transform_point(launcher_t.transform_point(tip_local))
                        .xy()
                })
                .unwrap_or_else(|| transform.translation.xy());

            let shape = SHAPES[summoner.foe_dist.sample(&mut rng)];
            msg.write(GameMsg::SpawnFoe(shape, spawn_pos, Some(ent), Some(angle)));
            if in_viewport(
                transform.translation,
                vw,
                Vec2::splat(-AUDIO_PADDING),
                player_pos,
            ) {
                audio.write(AudioMsg::FoeLaunch);
            }
            summoner.since = 0.;

            let recoil_dir = -direction.xy().normalize_or_zero();
            foe.knockback = Some(recoil_dir * LAUNCH_RECOIL_SPEED);

            if let Some(ch) = children {
                for c in ch.iter() {
                    if let Ok((_, mut foe_launcher)) = launcher_query.get_mut(c) {
                        foe_launcher.recoil = 1.0;
                        break;
                    }
                }
            }
        }
    }
}

pub fn summoner_foe(
    time: Res<Time<Virtual>>,
    mut query: Query<(&mut Foe, &mut Transform), With<Summoner>>,
    player: Single<&Transform, (With<Player>, Without<Foe>)>,
    window: Single<&Window>,
) {
    let dt = time.delta_secs();
    let viewport_width = viewport_width(&window);
    let player_pos = player.translation.xy();

    for (mut foe, mut transform) in &mut query {
        if !foe.entered_viewport
            && in_viewport(
                transform.translation,
                viewport_width,
                Vec2::splat(-FOE_SIZE),
                player_pos,
            )
        {
            foe.entered_viewport = true;
        }
        if foe.knockback.is_some() {
            knockback(&mut foe, &mut transform, dt);
        } else {
            let pos = transform.translation.xy();

            let rel = pos - player_pos;
            let dist = rel.length();
            let radial = (-rel).normalize_or_zero();
            let tangential = Vec2::new(-rel.y, rel.x).normalize_or_zero();

            let radial_weight =
                ((dist - SUMMONER_ORBIT_RADIUS) / SUMMONER_ORBIT_RADIUS).clamp(-1.0, 1.0);

            let dir = (radial * radial_weight + tangential).normalize_or_zero();
            let dirs = foe.shape.vertex_dirs();
            let rot_speed = foe.rot_speed();
            let mov_speed = foe.mov_speed();
            move_nearest_vertex_towards(
                &mut transform,
                dir,
                &mut foe.leading_dir,
                dirs,
                rot_speed,
                mov_speed,
                dt,
            );
        }
    }
}

pub fn launcher_foe(
    time: Res<Time<Virtual>>,
    mut query: Query<(&mut Foe, &mut Launcher, &mut Transform)>,
    window: Single<&Window>,
    player: Single<&Transform, (With<Player>, Without<Launcher>)>,
) {
    let dt = time.delta_secs();
    let viewport_width = viewport_width(&window);
    let player_pos = player.translation.xy();

    for (mut foe, mut launcher, mut transform) in &mut query {
        if !foe.entered_viewport
            && in_viewport(
                transform.translation,
                viewport_width,
                Vec2::splat(-FOE_SIZE),
                player_pos,
            )
        {
            foe.entered_viewport = true;
        }
        if foe.knockback.is_some() {
            knockback(&mut foe, &mut transform, dt);
            continue;
        }

        let currently_in_viewport = foe.entered_viewport
            && in_viewport(
                transform.translation,
                viewport_width,
                Vec2::splat(FOE_SIZE),
                player_pos,
            );
        if !currently_in_viewport {
            launcher.target_offset = hexagon_target_offset(
                transform.translation.xy(),
                player_pos,
                viewport_width,
                launcher.target_frac,
            );
        }
        let target = player_pos + launcher.target_offset;
        let pos = transform.translation.xy();
        let to_target = target - pos;
        let dist = to_target.length();

        if dist == 0. || dist < foe.mov_speed() * dt {
            transform.translation.x = target.x;
            transform.translation.y = target.y;
        } else {
            let dir = to_target.normalize();
            transform.translation += (dir * foe.mov_speed() * dt).extend(0.);
            transform.rotate_z(foe.rot_speed() * dt);
        }
    }
}

pub fn foe_launcher(
    time: Res<Time<Virtual>>,
    mut query: Query<(&mut Foe, &mut Launcher, &Transform, &Children)>,
    mut launcher_query: Query<(&Transform, &mut FoeLauncher)>,
    player: Single<&Transform, With<Player>>,
    window: Single<&Window>,
    mut msg: MessageWriter<GameMsg>,
    mut audio: MessageWriter<AudioMsg>,
) {
    let dt = time.delta_secs();
    let player_pos = player.translation.xy();
    let vw = viewport_width(&window);

    for (mut foe, mut launcher, foe_transform, children) in &mut query {
        launcher.since += dt;

        if launcher.since >= launcher.delay {
            launcher.since = 0.;

            for child in children.iter() {
                if let Ok((launcher_transform, mut foe_launcher)) = launcher_query.get_mut(child) {
                    let tip_local = Vec3::new(HEXAGON_LAUNCHER_LENGTH, 0., 0.);
                    let tip_world = foe_transform
                        .transform_point(launcher_transform.transform_point(tip_local));
                    let direction =
                        (player_pos - foe_transform.translation.xy()).normalize_or_zero();
                    if !NO_OBSTACLES {
                        msg.write(GameMsg::SpawnObstacle(tip_world.xy(), direction));
                    }
                    if in_viewport(
                        foe_transform.translation,
                        vw,
                        Vec2::splat(-AUDIO_PADDING),
                        player_pos,
                    ) {
                        audio.write(AudioMsg::FoeLaunch);
                    }
                    foe.knockback = Some(-direction * LAUNCH_RECOIL_SPEED);
                    foe_launcher.recoil = 1.0;
                    break;
                }
            }
        }
    }
}

pub fn track_player_for_foe_launcher(
    mut query: Query<(&Transform, &Children), Or<(With<Launcher>, With<Summoner>)>>,
    mut launcher_query: Query<
        (&mut Transform, &mut FoeLauncher),
        (Without<Launcher>, Without<Summoner>),
    >,
    player: Single<
        &Transform,
        (
            With<Player>,
            Without<Launcher>,
            Without<Summoner>,
            Without<FoeLauncher>,
        ),
    >,
    time: Res<Time<Virtual>>,
) {
    let dt = time.delta_secs();
    for (foe_transform, children) in &mut query {
        for child in children.iter() {
            if let Ok((mut launcher_transform, mut foe_launcher)) = launcher_query.get_mut(child) {
                let player_world = player.translation.xy();
                let hex_pos = foe_transform.translation.xy();
                let to_player = player_world - hex_pos;
                let target_angle = to_player.to_angle();

                let (_, _, hex_rot_z) = foe_transform.rotation.to_euler(EulerRot::XYZ);
                let local_angle = target_angle - hex_rot_z;

                launcher_transform.rotation = Quat::from_rotation_z(local_angle);

                if foe_launcher.recoil > 0.0 {
                    foe_launcher.recoil =
                        (foe_launcher.recoil - dt / LAUNCHER_ARM_RECOIL_DURATION).max(0.0);
                }
                launcher_transform.scale.x =
                    1.0 - foe_launcher.recoil * (1.0 - LAUNCHER_ARM_RECOIL_MIN_SCALE);
            }
        }
    }
}

pub fn camera_follow(
    player: Single<&Transform, With<Player>>,
    mut camera: Single<&mut Transform, (With<Camera2d>, Without<Player>)>,
) {
    camera.translation.x = player.translation.x;
    camera.translation.y = player.translation.y;
}

fn in_viewport(pos: Vec3, viewport_width: f32, padding: Vec2, center: Vec2) -> bool {
    pos.x > center.x - viewport_width / 2. + padding.x
        && pos.x < center.x + viewport_width / 2. - padding.x
        && pos.y > center.y - VIEWPORT_HEIGHT / 2. + padding.y
        && pos.y < center.y + VIEWPORT_HEIGHT / 2. - padding.y
}

pub fn tracking_foe(
    time: Res<Time<Virtual>>,
    mut query: Query<(Entity, &mut Foe, &mut Transform), (With<Tracking>, Without<Player>)>,
    non_tracking: Query<(Entity, &Transform), (With<Foe>, Without<Tracking>, Without<Player>)>,
    player_transform: Single<&Transform, With<Player>>,
    window: Single<&Window>,
) {
    let player_translation = player_transform.translation.xy();
    let viewport_width = viewport_width(&window);
    let dt = time.delta_secs();

    let mut positions: Vec<(Entity, Vec2)> = query
        .iter()
        .map(|(e, _, t)| (e, t.translation.xy()))
        .collect();
    positions.extend(non_tracking.iter().map(|(e, t)| (e, t.translation.xy())));

    for (entity, mut foe, mut transform) in &mut query {
        if !foe.entered_viewport
            && in_viewport(
                transform.translation,
                viewport_width,
                Vec2::splat(-FOE_SIZE),
                player_translation,
            )
        {
            foe.entered_viewport = true;
        }
        let pos = transform.translation.xy();
        let mut sep = Vec2::ZERO;
        for (other_entity, other_pos) in &positions {
            if *other_entity == entity {
                continue;
            }
            let diff = pos - *other_pos;
            let dist = diff.length();
            if dist < FOE_SEPARATION_RADIUS && dist > 0. {
                let t = 1. - dist / FOE_SEPARATION_RADIUS;
                sep += diff.normalize() * t * t;
            }
        }
        let sep_push = sep.clamp_length_max(1.) * FOE_SEPARATION_WEIGHT;

        if foe.knockback.is_some() {
            knockback(&mut foe, &mut transform, dt);
            transform.translation += sep_push.extend(0.) * foe.mov_speed() * dt;
        } else {
            let toward_player = (player_translation - pos).normalize_or_zero();
            let desired = (toward_player + sep_push).normalize_or_zero();
            let dirs = foe.shape.vertex_dirs();
            let rot_speed = foe.rot_speed();
            let mov_speed = foe.mov_speed();
            move_nearest_vertex_towards(
                &mut transform,
                desired,
                &mut foe.leading_dir,
                dirs,
                rot_speed,
                mov_speed,
                dt,
            );
        }
    }
}

fn knockback(foe: &mut Foe, transform: &mut Transform, dt: f32) {
    if let Some(vel) = &mut foe.knockback {
        transform.translation += Vec3::new(vel.x, vel.y, 0.) * dt;
        *vel *= (1. - KNOCKBACK_DECAY * dt).clamp(0., 1.);
        if vel.length_squared() < KNOCKBACK_STOP_SPEED * KNOCKBACK_STOP_SPEED {
            foe.knockback = None;
        }
    }
}

fn move_nearest_vertex_towards(
    transform: &mut Transform,
    target_dir: Vec2,
    leading_dir: &mut Vec2,
    dirs: &[Vec2],
    rot_speed: f32,
    mov_speed: f32,
    dt: f32,
) {
    if target_dir == Vec2::ZERO {
        return;
    }
    let target_local = (transform.rotation.inverse() * target_dir.extend(0.)).xy();
    if dirs.len() > 1 && leading_dir.dot(target_local) < COS_MIN_LEADING_VERTEX_ALIGNMENT {
        *leading_dir = *dirs
            .iter()
            .max_by(|a, b| a.dot(target_local).total_cmp(&b.dot(target_local)))
            .unwrap();
    }

    let snap = Quat::from_rotation_z(target_dir.to_angle() - leading_dir.to_angle());
    transform.rotation = transform.rotation.rotate_towards(snap, rot_speed * dt);

    let move_dir = (transform.rotation * leading_dir.extend(0.)).xy();
    transform.translation += (move_dir * mov_speed * dt).extend(0.);
}

pub fn projectile(
    mut projectiles_query: Query<(Entity, &mut Projectile, &mut Transform), With<Projectile>>,
    mut msg: MessageWriter<GameMsg>,
    mut audio: MessageWriter<AudioMsg>,
    mut enemies_query: Query<
        (
            Entity,
            &mut Foe,
            &Transform,
            Option<&mut Summoner>,
            Option<&mut Launcher>,
        ),
        (Without<Projectile>,),
    >,
    stats: Single<(&mut Stats, &mut Text)>,
    time: Res<Time<Virtual>>,
    cache: Res<FoePointsCache>,
    window: Single<&Window>,
    player: Single<&Transform, (With<Player>, Without<Projectile>)>,
) {
    let (mut stats, mut score_text) = stats.into_inner();
    let player_pos = player.translation.xy();
    let vw = viewport_width(&window);
    let mut score_change = false;
    for (projectile_entity, projectile, mut projectile_transform) in &mut projectiles_query {
        if let Ok((target_entity, mut targeted_foe, target_transform, summoner, launcher_foe)) =
            enemies_query.get_mut(projectile.target)
        {
            let Some(e_points) = cache.0.get(&target_entity) else {
                continue;
            };
            let e_points = e_points.as_slice();
            let direction = (target_transform.translation - projectile_transform.translation)
                .xy()
                .normalize_or_zero();
            projectile_transform.translation +=
                direction.extend(0.) * PROJECTILE_MOVEMENT_SPEED * time.delta_secs();

            if circle_polygon_collide(
                projectile_transform.translation.xy(),
                PROJECTILE_RADIUS,
                e_points,
            )
            .is_some()
            {
                if let Some(mut s) = summoner {
                    s.since = (s.since - PROJECTILE_INC_TIME).max(0.);
                }
                if let Some(mut f) = launcher_foe {
                    f.since = (f.since - PROJECTILE_INC_TIME).max(0.);
                }
                msg.write(GameMsg::Despawn(projectile_entity));
                if targeted_foe.keys_not_hit() == 0 {
                    continue;
                }
                targeted_foe.cleared += 1;
                if targeted_foe.keys_not_hit() == 0 {
                    msg.write(GameMsg::Explosion(target_transform.translation.xy()));
                    if in_viewport(
                        target_transform.translation,
                        vw,
                        Vec2::splat(-AUDIO_PADDING),
                        player_pos,
                    ) {
                        audio.write(AudioMsg::Explosion);
                    }
                    msg.write(GameMsg::Despawn(target_entity));

                    stats.inc_score(targeted_foe.num_points());
                    if targeted_foe.skipped == 0 {
                        stats.defeated += 1;
                    }
                    score_change = true;
                }
            }
        } else {
            msg.write(GameMsg::Despawn(projectile_entity));
        }
    }
    if score_change {
        stats.show(&mut score_text);
    }
}

fn project_onto_axis(polygon: &[Vec3], axis: Vec2) -> (f32, f32) {
    let mut min = polygon[0].xy().dot(axis);
    let mut max = min;

    for vertex in polygon.iter().skip(1) {
        let proj = vertex.xy().dot(axis);
        min = min.min(proj);
        max = max.max(proj);
    }

    (min, max)
}

fn collide(a: &[Vec3], b: &[Vec3], padding: Option<f32>) -> Option<(Vec2, bool)> {
    let edges_a = a
        .iter()
        .zip(a.iter().cycle().skip(1))
        .map(|(p1, p2)| *p2 - *p1);

    let edges_b = b
        .iter()
        .zip(b.iter().cycle().skip(1))
        .map(|(p1, p2)| *p2 - *p1);

    let mut min_overlap = f32::INFINITY;
    let mut collision_normal = Vec2::ZERO;
    let mut a_to_b = true;

    for edge in edges_a.chain(edges_b) {
        if edge.length_squared() == 0. {
            continue;
        }
        let axis = Vec2::new(-edge.y, edge.x).normalize();

        let (mut min_a, mut max_a) = project_onto_axis(a, axis);
        let (mut min_b, mut max_b) = project_onto_axis(b, axis);

        if let Some(p) = padding {
            min_a -= p;
            max_a += p;
            min_b -= p;
            max_b += p;
        }

        if max_a < min_b || max_b < min_a {
            return None;
        }

        let overlap = f32::min(max_a, max_b) - f32::max(min_a, min_b);
        if overlap < min_overlap {
            min_overlap = overlap;
            collision_normal = axis;
            a_to_b = (max_a - min_b) < (max_b - min_a);
        }
    }

    Some((collision_normal, a_to_b))
}

fn circle_polygon_collide(circle_center: Vec2, radius: f32, polygon: &[Vec3]) -> Option<Vec2> {
    let mut smallest_overlap = f32::MAX;
    let mut smallest_axis = Vec2::ZERO;

    for (p1, p2) in polygon.iter().zip(polygon.iter().cycle().skip(1)) {
        let edge = *p2 - *p1;
        if edge.length_squared() == 0. {
            continue;
        }
        let axis = Vec2::new(-edge.y, edge.x).normalize();

        let (min_poly, max_poly) = project_onto_axis(polygon, axis);
        let proj_center = circle_center.dot(axis);

        let min_circle = proj_center - radius;
        let max_circle = proj_center + radius;

        if max_circle < min_poly || max_poly < min_circle {
            return None;
        }

        let overlap = f32::min(max_poly, max_circle) - f32::max(min_poly, min_circle);
        if overlap < smallest_overlap {
            smallest_overlap = overlap;
            smallest_axis = axis;
        }
    }

    if let Some(closest) = closest_point_on_polygon(circle_center, polygon) {
        let axis = (circle_center - closest).normalize_or_zero();
        if axis.length_squared() != 0. {
            let (min_poly, max_poly) = project_onto_axis(polygon, axis);
            let proj_center = circle_center.dot(axis);

            let min_circle = proj_center - radius;
            let max_circle = proj_center + radius;

            if max_circle < min_poly || max_poly < min_circle {
                return None;
            }

            let overlap = f32::min(max_poly, max_circle) - f32::max(min_poly, min_circle);
            if overlap < smallest_overlap {
                smallest_axis = axis;
            }
        }
    }

    let centroid = polygon.iter().map(|p| p.xy()).sum::<Vec2>() / polygon.len() as f32;
    if (circle_center - centroid).dot(smallest_axis) < 0. {
        smallest_axis = -smallest_axis;
    }

    Some(smallest_axis)
}

fn closest_point_on_polygon(point: Vec2, polygon: &[Vec3]) -> Option<Vec2> {
    let mut closest = None;
    let mut min_dist_sq = f32::INFINITY;

    for (p1, p2) in polygon.iter().zip(polygon.iter().cycle().skip(1)) {
        let a = p1.xy();
        let b = p2.xy();
        let closest_point = closest_point_on_segment(point, a, b);
        let dist_sq = (point - closest_point).length_squared();

        if dist_sq < min_dist_sq {
            min_dist_sq = dist_sq;
            closest = Some(closest_point);
        }
    }

    closest
}

fn closest_point_on_segment(p: Vec2, a: Vec2, b: Vec2) -> Vec2 {
    let ab = b - a;
    let len_sq = ab.length_squared();
    if len_sq == 0. {
        return a;
    }
    let t = ((p - a).dot(ab) / len_sq).clamp(0., 1.);
    a + ab * t
}

pub fn update_spawned_relations(
    mut tracking: Query<(Entity, &mut Foe), Without<Summoner>>,
    spawning: Query<Entity, With<Summoner>>,
    cache: Res<FoePointsCache>,
) {
    for (entity, mut foe) in &mut tracking {
        if let Some(parent) = foe.spawned_by {
            if spawning.get(parent).is_ok() {
                if let (Some(points), Some(points_parent)) =
                    (cache.0.get(&entity), cache.0.get(&parent))
                    && collide(
                        points.as_slice(),
                        points_parent.as_slice(),
                        Some(SUMMONER_COLLISION_PADDING),
                    )
                    .is_none()
                {
                    foe.spawned_by = None;
                }
            } else {
                foe.spawned_by = None;
            }
        }
    }
}

pub fn foe_collisions(
    mut msg: MessageWriter<GameMsg>,
    mut audio: MessageWriter<AudioMsg>,
    mut query: Query<(Entity, &mut Foe, &Transform), Without<Player>>,
    stats: Single<(&mut Stats, &mut Text)>,
    window: Single<&Window>,
    cache: Res<FoePointsCache>,
    player: Single<&Transform, With<Player>>,
) {
    let (mut stats, mut score_text) = stats.into_inner();
    let mut score_change = false;
    let mut iter = query.iter_combinations_mut();
    let viewport_width = viewport_width(&window);
    let player_pos = player.translation.xy();

    while let Some(
        [
            (entity_a, mut foe_a, transform_a),
            (entity_b, mut foe_b, transform_b),
        ],
    ) = iter.fetch_next()
    {
        let (Some(points_a), Some(points_b)) = (cache.0.get(&entity_a), cache.0.get(&entity_b))
        else {
            continue;
        };

        if foe_a.spawned_by != Some(entity_b)
            && foe_b.spawned_by != Some(entity_a)
            && let Some((normal, a_to_b)) = collide(points_a.as_slice(), points_b.as_slice(), None)
        {
            let new_collision = !foe_a.colliding || !foe_b.colliding;
            if !foe_a.colliding {
                foe_a.collision(
                    &mut msg,
                    &mut audio,
                    entity_a,
                    transform_a.translation,
                    if a_to_b { -normal } else { normal },
                    viewport_width,
                    player_pos,
                );
            }
            if !foe_b.colliding {
                foe_b.collision(
                    &mut msg,
                    &mut audio,
                    entity_b,
                    transform_b.translation,
                    if a_to_b { normal } else { -normal },
                    viewport_width,
                    player_pos,
                );
            }
            if new_collision
                && in_viewport(
                    transform_a.translation,
                    viewport_width,
                    Vec2::ZERO,
                    player_pos,
                )
                && in_viewport(
                    transform_b.translation,
                    viewport_width,
                    Vec2::ZERO,
                    player_pos,
                )
            {
                stats.inc_score(1);
                score_change = true;
            }
        }
    }
    if score_change {
        stats.show(&mut score_text);
    }
}

pub fn explosion_system(
    mut materials: ResMut<Assets<ColorMaterial>>,
    mut query: Query<(Entity, &mut Transform, &mut ExplosionParticle)>,
    time: Res<Time<Virtual>>,
    mut msg: MessageWriter<GameMsg>,
) {
    let dt = time.delta_secs();

    for (entity, mut transform, mut particle) in &mut query {
        particle.lifetime -= dt;
        if let Some(mut material) = materials.get_mut(&particle.material) {
            let alpha = particle.lifetime.max(0.) / EXPLOSION_PARTICLE_MAX_LIFETIME;
            material
                .color
                .set_alpha(alpha * EXPLOSION_PARTICLE_INITIAL_ALPHA);
        }
        transform.translation.x += particle.velocity.x * dt;
        transform.translation.y += particle.velocity.y * dt;
        if particle.lifetime <= 0. {
            msg.write(GameMsg::Despawn(entity));
        }
    }
}

pub fn select_pulse_system(
    mut materials: ResMut<Assets<ColorMaterial>>,
    mut query: Query<(Entity, &mut Transform, &mut SelectPulse)>,
    time: Res<Time<Virtual>>,
    mut msg: MessageWriter<GameMsg>,
) {
    let dt = time.delta_secs();
    for (entity, mut transform, mut pulse) in &mut query {
        pulse.lifetime -= dt;
        let frac = pulse.lifetime.max(0.) / SELECT_PULSE_LIFETIME;
        if let Some(mut material) = materials.get_mut(&pulse.material) {
            material.color.set_alpha(frac * SELECT_PULSE_INITIAL_ALPHA);
        }
        let scale = 1. + (SELECT_PULSE_END_SCALE - 1.) * (1. - frac);
        transform.scale = Vec3::splat(scale);
        if pulse.lifetime <= 0. {
            msg.write(GameMsg::Despawn(entity));
        }
    }
}

pub fn player_collisions(
    mut enemies: Query<(Entity, &mut Foe, &Transform), Without<Player>>,
    obstacles: Query<&Transform, (With<Obstacle>, Without<Player>)>,
    mut msg: MessageWriter<GameMsg>,
    mut audio: MessageWriter<AudioMsg>,
    player: Single<(Entity, &Transform), With<Player>>,
    indicator: Single<Entity, With<Indicator>>,
    arrow_pivot: Single<Entity, With<SelectionArrowPivot>>,
    mut stats: Single<&mut Stats>,
    cache: Res<FoePointsCache>,
) {
    if !stats.running {
        return;
    }
    let (player_entity, player_transform) = player.into_inner();
    let player_points = PLAYER_LOCAL_TRIANGLE.map(|p| player_transform.transform_point(p));

    let closest_contact = |center: Vec2, fallback: Vec2| {
        player_points
            .iter()
            .min_by(|a, b| {
                a.xy()
                    .distance_squared(center)
                    .partial_cmp(&b.xy().distance_squared(center))
                    .unwrap()
            })
            .map(|v| v.xy())
            .unwrap_or(fallback)
    };

    let mut hit = false;
    let mut contact = player_transform.translation.xy();
    for (entity, mut e, foe_transform) in enemies.iter_mut() {
        let Some(points) = cache.0.get(&entity) else {
            continue;
        };
        if let Some((normal, a_to_b)) = collide(points.as_slice(), &player_points, None) {
            if !hit {
                contact = closest_contact(foe_transform.translation.xy(), contact);
                stats.cause = Some(e.shape.name());
            }
            hit = true;
            e.add_collision(if a_to_b { -normal } else { normal });
        }
    }

    for o_transform in obstacles.iter() {
        if circle_polygon_collide(
            o_transform.translation.xy(),
            OBSTACLE_RADIUS,
            &player_points,
        )
        .is_some()
        {
            if !hit {
                contact = closest_contact(o_transform.translation.xy(), contact);
                stats.cause = Some("obstacle");
            }
            hit = true;
        }
    }

    if hit && !INVINCIBLE {
        msg.write(GameMsg::Explosion(contact));
        audio.write(AudioMsg::End);
        msg.write(GameMsg::Invisible(player_entity));
        msg.write(GameMsg::Invisible(*indicator));
        msg.write(GameMsg::Invisible(*arrow_pivot));
        msg.write(GameMsg::GameEnd);
        stats.running = false;
    }
}

fn spawn_location(width: f32, spawner: &mut Spawner) -> Vec2 {
    let w = width / 2. + SPAWN_MARGIN;
    let h = VIEWPORT_HEIGHT / 2. + SPAWN_MARGIN;

    let side = spawner.next_side;
    spawner.next_side = (side + 1) % 4;

    match side {
        0 => Vec2::new(-w, rand::random_range(-h..h)),
        1 => Vec2::new(w, rand::random_range(-h..h)),
        2 => Vec2::new(rand::random_range(-w..w), h),
        _ => Vec2::new(rand::random_range(-w..w), -h),
    }
}

pub fn spawner(
    time: Res<Time<Fixed>>,
    stats: Single<&Stats>,
    mut msg: MessageWriter<GameMsg>,
    mut spawner: ResMut<Spawner>,
    window: Single<&Window>,
    config: Res<Config>,
    player: Single<&Transform, With<Player>>,
    foes: Query<(&Transform, &Foe)>,
) {
    spawner.foe_delay -= time.delta_secs();
    spawner.lull = (spawner.lull - time.delta_secs()).max(0.);

    if ONE_FOE && !foes.is_empty() {
        return;
    }

    let progress = stats.defeated as f32;
    let player_pos = player.translation.xy();
    let target = threat_target(progress, config.max_difficulty);
    let threat: f32 = foes
        .iter()
        .map(|(t, f)| {
            let d = (t.translation.xy().distance(player_pos) / FOE_SIZE).max(1.);
            f.keys_not_hit() as f32 / d
        })
        .sum();
    if threat >= target {
        spawner.lull = THREAT_LULL_TIME;
    }
    let gated = !MIN_DELAY && (threat >= target || spawner.lull > 0.);

    if spawner.foe_delay <= 0. && !gated {
        let mut rng = rand::rng();
        let weights = foe_weights(progress, config.max_difficulty);
        spawner.foe_dist = WeightedIndex::new(weights).unwrap();

        let width = viewport_width(&window);

        let shape = SHAPES[spawner.foe_dist.sample(&mut rng)];

        let pos = (0..FOE_SPAWN_RETRY)
            .map(|_| spawn_location(width, &mut spawner) + player_pos)
            .find(|candidate| {
                foes.iter()
                    .all(|(t, _)| t.translation.xy().distance(*candidate) >= FOE_SEPARATION_RADIUS)
            })
            .unwrap_or_else(|| spawn_location(width, &mut spawner) + player_pos);

        msg.write(GameMsg::SpawnFoe(shape, pos, None, None));
        spawner.foe_delay_mu = spawner_foe_delay_mu(progress, config.max_difficulty);

        spawner.foe_delay = rand::random_range(
            spawner.foe_delay_mu - SPAWN_DELTA..spawner.foe_delay_mu + SPAWN_DELTA,
        )
    }
}

pub fn reset_collisions(mut enemies: Query<&mut Foe>, mut obstacles: Query<&mut Obstacle>) {
    for mut e in enemies.iter_mut() {
        if e.colliding {
            e.colliding = false;
        }
    }
    for mut o in obstacles.iter_mut() {
        if o.colliding {
            o.colliding = false;
        }
    }
}

pub fn track_selected_foe(
    indicator: Single<
        (Entity, &mut Transform),
        (
            With<Indicator>,
            Without<PlayerLauncher>,
            Without<Targeted>,
            Without<Player>,
            Without<SelectionArrowPivot>,
        ),
    >,
    player: Single<
        (&Transform, &mut Player),
        (
            Without<PlayerLauncher>,
            Without<Indicator>,
            Without<Targeted>,
            Without<SelectionArrowPivot>,
        ),
    >,
    arrow_pivot: Single<
        (Entity, &mut Transform),
        (
            With<SelectionArrowPivot>,
            Without<Indicator>,
            Without<Player>,
            Without<PlayerLauncher>,
            Without<Targeted>,
        ),
    >,
    selected: Query<
        &Transform,
        (
            With<Targeted>,
            Without<Indicator>,
            Without<PlayerLauncher>,
            Without<Player>,
            Without<SelectionArrowPivot>,
        ),
    >,
    mut msg: MessageWriter<GameMsg>,
    stats: Single<&Stats>,
) {
    if !stats.running {
        return;
    }
    let (indicator_entity, mut indicator_transform) = indicator.into_inner();
    let (arrow_pivot_entity, mut arrow_pivot_transform) = arrow_pivot.into_inner();
    let (player_transform, mut player) = player.into_inner();
    if let Ok(selected_transform) = selected.single()
        && player.selected.is_some()
    {
        point_launcher(
            player_transform,
            &mut arrow_pivot_transform,
            selected_transform,
        );
        indicator_transform.translation.x = selected_transform.translation.x;
        indicator_transform.translation.y = selected_transform.translation.y;
        if !player.selection_active {
            msg.write(GameMsg::Visible(indicator_entity));
            msg.write(GameMsg::Visible(arrow_pivot_entity));
            player.selection_active = true;
        }
    } else if player.selection_active {
        msg.write(GameMsg::Invisible(indicator_entity));
        msg.write(GameMsg::Invisible(arrow_pivot_entity));
        player.selection_active = false;
    }
}

pub fn obstacle_collisions(
    mut enemies: Query<(Entity, &mut Foe, &mut Transform), (Without<Obstacle>, Without<Player>)>,
    mut obstacles: Query<(&mut Obstacle, &Transform), Without<Foe>>,
    mut msg: MessageWriter<GameMsg>,
    mut audio: MessageWriter<AudioMsg>,
    window: Single<&Window>,
    cache: Res<FoePointsCache>,
    player: Single<&Transform, (With<Player>, Without<Foe>, Without<Obstacle>)>,
) {
    let viewport_width = viewport_width(&window);
    let player_pos = player.translation.xy();

    for (mut o, o_transform) in &mut obstacles {
        for (e_ent, mut e, e_transform) in enemies.iter_mut() {
            let Some(e_points) = cache.0.get(&e_ent) else {
                continue;
            };
            if !e.colliding
                && let Some(normal) = circle_polygon_collide(
                    o_transform.translation.xy(),
                    OBSTACLE_RADIUS,
                    e_points.as_slice(),
                )
            {
                let pos = e_transform.translation;
                if !o.colliding {
                    o.velocity = normal * o.velocity.length().max(OBSTACLE_MIN_SPEED);
                    o.colliding = true;
                }
                e.collision(
                    &mut msg,
                    &mut audio,
                    e_ent,
                    pos,
                    -normal,
                    viewport_width,
                    player_pos,
                );
            }
        }
    }
    let mut iter = obstacles.iter_combinations_mut();
    while let Some([(mut a, a_transform), (mut b, b_transform)]) = iter.fetch_next() {
        if a.colliding || b.colliding {
            continue;
        }
        if a_transform.translation.distance(b_transform.translation) < OBSTACLE_RADIUS * 2. {
            a.colliding = true;
            b.colliding = true;
            let a_to_b = (b_transform.translation - a_transform.translation)
                .xy()
                .normalize_or_zero();
            let new_speed_a = a.velocity.length().max(OBSTACLE_MIN_SPEED);
            let new_speed_b = b.velocity.length().max(OBSTACLE_MIN_SPEED);
            a.velocity = -a_to_b * new_speed_a;
            b.velocity = a_to_b * new_speed_b;
        }
    }
}

pub fn point_launcher(
    player_transform: &Transform,
    launcher_transform: &mut Transform,
    target: &Transform,
) {
    let launcher_global_pos = player_transform.transform_point(launcher_transform.translation);
    let to_target_world = (target.translation - launcher_global_pos).normalize_or_zero();
    let to_target_local = player_transform.rotation.conjugate() * to_target_world;
    let angle = Vec2::Y.angle_to(to_target_local.xy());
    launcher_transform.rotation = Quat::from_rotation_z(angle);
}

pub fn obstacle(
    mut obstacles: Query<(Entity, &mut Obstacle, &mut Transform)>,
    mut msg: MessageWriter<GameMsg>,
    time: Res<Time<Virtual>>,
    window: Single<&Window>,
    player: Single<&Transform, (With<Player>, Without<Obstacle>)>,
) {
    let viewport_width = viewport_width(&window);
    let dt = time.delta_secs();
    let player_pos = player.translation.xy();
    for (ent, o, mut transform) in obstacles.iter_mut() {
        transform.translation += o.velocity.extend(0.) * dt;
        if !in_viewport(
            transform.translation,
            viewport_width,
            Vec2::new(-viewport_width / 2., -VIEWPORT_HEIGHT / 2.),
            player_pos,
        ) {
            msg.write(GameMsg::Despawn(ent));
        }
    }
}

pub fn despawner(mut commands: Commands, despawn: Query<(Entity, &ToDespawn)>) {
    for (e, _) in despawn {
        commands.entity(e).despawn();
    }
}

pub fn slowdown_time(
    mut slowdown: Single<&mut Slowdown>,
    rtime: Res<Time<Real>>,
    mut vtime: ResMut<Time<Virtual>>,
    screen: Res<State<GameScreen>>,
    mut next_screen: ResMut<NextState<GameScreen>>,
) {
    if let GameScreen::Running = **screen {
        slowdown.time -= rtime.delta_secs();

        if slowdown.time <= 0. {
            vtime.pause();
            next_screen.set(GameScreen::End);
        } else {
            let total = GAME_OVER_SLOWDOWN_REAL_TIME;
            let linear = 1. - (slowdown.time / total).clamp(0., 1.);
            let eased = linear.powf(0.4);
            let new_speed = 1. - eased * 0.9;
            vtime.set_relative_speed(new_speed);
        }
    }
}

fn launcher_ring_mesh(inner_r: f32, outer_r: f32, progress: f32) -> Mesh {
    let filled = (RING_RESOLUTIONS as f32 * progress.clamp(0., 1.)).ceil() as usize;
    let mut positions: Vec<[f32; 3]> = Vec::with_capacity((filled + 1) * 2);
    let mut indices: Vec<u32> = Vec::with_capacity(filled * 6);
    for i in 0..=filled {
        let t = if i == filled {
            progress
        } else {
            i as f32 / RING_RESOLUTIONS as f32
        };
        let theta = FRAC_PI_2 - t * TAU;
        let (sin, cos) = theta.sin_cos();
        positions.push([outer_r * cos, outer_r * sin, 0.]);
        positions.push([inner_r * cos, inner_r * sin, 0.]);
    }
    for i in 0..filled {
        let b = (i * 2) as u32;
        indices.extend_from_slice(&[b, b + 1, b + 2, b + 1, b + 2, b + 3]);
    }
    let mut mesh = Mesh::new(
        PrimitiveTopology::TriangleList,
        bevy::asset::RenderAssetUsages::default(),
    );
    mesh.insert_attribute(Mesh::ATTRIBUTE_POSITION, positions);
    mesh.insert_indices(bevy::mesh::Indices::U32(indices));
    mesh
}

pub fn update_launcher_ring(
    fuel: Res<Fuel>,
    mut meshes: ResMut<Assets<Mesh>>,
    ring: Single<(&Mesh2d, &mut Visibility), With<LauncherRing>>,
    stats: Single<&Stats>,
) {
    let m = fuel.0;
    let (mesh2d, mut visibility) = ring.into_inner();
    *visibility = if stats.running && m > 0. {
        Visibility::Inherited
    } else {
        Visibility::Hidden
    };
    if fuel.is_changed()
        && let Some(mut mesh) = meshes.get_mut(mesh2d.id())
    {
        *mesh = launcher_ring_mesh(
            PLAYER_RING_RADIUS - PLAYER_RING_THICKNESS / 2.,
            PLAYER_RING_RADIUS + PLAYER_RING_THICKNESS / 2.,
            m,
        );
    }
}

fn countdown_scale(progress: f32) -> Vec3 {
    Vec3::splat(COUNTDOWN_START_SCALE - (COUNTDOWN_START_SCALE - 1.0) * progress)
}

pub fn update_countdown_indicators(
    mut indicators: Query<(&mut Transform, &ChildOf), With<CountdownIndicator>>,
    summoners: Query<&Summoner>,
    launchers: Query<&Launcher>,
) {
    for (mut transform, child_of) in &mut indicators {
        let parent = child_of.parent();
        if let Ok(summoner) = summoners.get(parent) {
            transform.scale = countdown_scale((summoner.since / summoner.delay).min(1.0));
        } else if let Ok(launcher) = launchers.get(parent) {
            transform.scale = countdown_scale((launcher.since / launcher.delay).min(1.0));
        }
    }
}

fn foe_char(foe: &Foe, palette: &ColorPalette, i: usize) -> (Option<char>, Color) {
    let visible_end = foe.orig_len.saturating_sub(foe.skipped);
    if i < foe.cleared || i >= visible_end {
        (None, Color::NONE)
    } else {
        (Some(foe.keys[i]), text_color(palette, i, foe.next_index).0)
    }
}

pub fn sync_foe_text(
    foe_query: Query<(&Foe, &Children), (Changed<Foe>, Without<ToDespawn>)>,
    mut foe_text_query: Query<(&mut Text2d, &mut TextColor, &Children), With<FoeText>>,
    mut span_query: Query<(&mut TextSpan, &mut TextColor), Without<FoeText>>,
    palette: Res<ColorPalette>,
) {
    for (foe, foe_children) in foe_query.iter() {
        for child in foe_children.iter() {
            let Ok((mut root, mut root_color, text_children)) = foe_text_query.get_mut(child)
            else {
                continue;
            };
            match foe_char(foe, &palette, 0) {
                (None, col) => {
                    if !root.0.is_empty() {
                        *root = Text2d::new("");
                    }
                    if root_color.0 != col {
                        root_color.0 = col;
                    }
                }
                (Some(ch), col) => {
                    if !root.0.starts_with(ch) {
                        *root = Text2d::new(ch);
                    }
                    if root_color.0 != col {
                        root_color.0 = col;
                    }
                }
            }
            for (j, span_entity) in text_children
                .iter()
                .take(foe.orig_len.saturating_sub(1))
                .enumerate()
            {
                let Ok((mut span, mut color)) = span_query.get_mut(span_entity) else {
                    continue;
                };
                match foe_char(foe, &palette, j + 1) {
                    (None, col) => {
                        if !span.0.is_empty() {
                            *span = TextSpan::new("");
                        }
                        if color.0 != col {
                            color.0 = col;
                        }
                    }
                    (Some(ch), col) => {
                        if !span.0.starts_with(ch) {
                            *span = TextSpan::new(ch);
                        }
                        if color.0 != col {
                            color.0 = col;
                        }
                    }
                }
            }
        }
    }
}

pub fn lock_foe_text(
    mut text_query: Query<
        (
            &mut Transform,
            &mut Visibility,
            &ChildOf,
            &TextLayoutInfo,
            &Children,
        ),
        (With<FoeText>, Without<Foe>, Without<Camera2d>),
    >,
    mut bg_query: Query<&mut Sprite, With<FoeTextBg>>,
    foe_query: Query<&Transform, (With<Foe>, Without<FoeText>, Without<ToDespawn>)>,
    camera: Single<&Transform, With<Camera2d>>,
    window: Single<&Window>,
) {
    let cam = camera.translation;
    let vw = viewport_width(&window);
    let half_vw = vw / 2.;
    let half_vh = VIEWPORT_HEIGHT / 2.;
    for (mut text_transform, mut vis, child_of, layout, children) in text_query.iter_mut() {
        let Ok(foe_transform) = foe_query.get(child_of.parent()) else {
            *vis = Visibility::Hidden;
            continue;
        };
        text_transform.rotation = foe_transform.rotation.inverse();
        let foe_pos = foe_transform.translation;
        let in_viewport = in_viewport(foe_pos, vw, Vec2::splat(-FOE_SIZE), cam.xy());
        *vis = if in_viewport {
            Visibility::Inherited
        } else {
            Visibility::Hidden
        };
        let size = layout.size / layout.scale_factor;
        if size.x > 0. {
            let pad = Vec2::new(FOE_FONT_SIZE * 0.5, -FOE_FONT_SIZE * 0.2);
            let bg_size = Some(size + pad);
            for child in children.iter() {
                if let Ok(mut sprite) = bg_query.get_mut(child)
                    && sprite.custom_size != bg_size
                {
                    sprite.custom_size = bg_size;
                }
            }
            if in_viewport {
                let half = (size + pad.max(Vec2::ZERO)) / 2.;
                let clamped = foe_pos.xy().clamp(
                    cam.xy() - Vec2::new(half_vw, half_vh) + half,
                    cam.xy() + Vec2::new(half_vw, half_vh) - half,
                );
                let local_offset =
                    foe_transform.rotation.inverse() * (clamped - foe_pos.xy()).extend(0.);
                let z_off = (child_of.parent().to_bits() % 256) as f32 * 0.001;
                text_transform.translation = local_offset.with_z(0.1 + z_off);
            }
        }
    }
}

pub fn fuel_charge(
    mut fuel: ResMut<Fuel>,
    keys: Res<ButtonInput<KeyCode>>,
    config: Res<Config>,
    stats: Single<&Stats>,
    time: Res<Time<Virtual>>,
) {
    if !stats.running || time.is_paused() {
        return;
    }
    if !config.engine_firing(&keys) {
        fuel.0 = (fuel.0 + FUEL_PASSIVE_RATE * time.delta_secs()).min(1.);
    }
}

pub fn update_stars(
    camera: Single<&Transform, (With<Camera2d>, Without<StarQuad>)>,
    quad: Single<
        (&mut Transform, &MeshMaterial2d<StarfieldMaterial>),
        (With<StarQuad>, Without<Camera2d>),
    >,
    mut mats: ResMut<Assets<StarfieldMaterial>>,
    window: Single<&Window>,
) {
    let (mut transform, handle) = quad.into_inner();
    let cam = camera.translation;
    let vw = viewport_width(&window);
    transform.translation = Vec3::new(cam.x, cam.y, STAR_Z_INDEX);
    transform.scale = Vec3::new(vw, VIEWPORT_HEIGHT, 1.);
    if let Some(mut mat) = mats.get_mut(&handle.0) {
        mat.view = Vec4::new(cam.x, cam.y, vw, VIEWPORT_HEIGHT);
    }
}
