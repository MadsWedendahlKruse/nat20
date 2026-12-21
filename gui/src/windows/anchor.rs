use std::{
    cell::RefCell,
    collections::{BTreeMap, HashMap},
    rc::Rc,
};

use imgui::{Condition, WindowFlags};

const AUTO_RESIZE: [f32; 2] = [0.0, 0.0];

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum HorizontalAnchor {
    Left,
    Center,
    Right,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum VerticalAnchor {
    Top,
    Center,
    Bottom,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct WindowAnchor {
    pub horizontal: HorizontalAnchor,
    pub vertical: VerticalAnchor,
}

impl WindowAnchor {
    pub fn new(horizontal: HorizontalAnchor, vertical: VerticalAnchor) -> Self {
        Self {
            horizontal,
            vertical,
        }
    }
}

pub static TOP_LEFT: WindowAnchor = WindowAnchor {
    horizontal: HorizontalAnchor::Left,
    vertical: VerticalAnchor::Top,
};

pub static TOP_CENTER: WindowAnchor = WindowAnchor {
    horizontal: HorizontalAnchor::Center,
    vertical: VerticalAnchor::Top,
};

pub static TOP_RIGHT: WindowAnchor = WindowAnchor {
    horizontal: HorizontalAnchor::Right,
    vertical: VerticalAnchor::Top,
};

pub static CENTER_LEFT: WindowAnchor = WindowAnchor {
    horizontal: HorizontalAnchor::Left,
    vertical: VerticalAnchor::Center,
};

pub static CENTER: WindowAnchor = WindowAnchor {
    horizontal: HorizontalAnchor::Center,
    vertical: VerticalAnchor::Center,
};

pub static CENTER_RIGHT: WindowAnchor = WindowAnchor {
    horizontal: HorizontalAnchor::Right,
    vertical: VerticalAnchor::Center,
};

pub static BOTTOM_LEFT: WindowAnchor = WindowAnchor {
    horizontal: HorizontalAnchor::Left,
    vertical: VerticalAnchor::Bottom,
};

pub static BOTTOM_CENTER: WindowAnchor = WindowAnchor {
    horizontal: HorizontalAnchor::Center,
    vertical: VerticalAnchor::Bottom,
};

pub static BOTTOM_RIGHT: WindowAnchor = WindowAnchor {
    horizontal: HorizontalAnchor::Right,
    vertical: VerticalAnchor::Bottom,
};

/// What the manager remembers about a window between frames
#[derive(Debug, Clone)]
struct Placement {
    stack_order: i32,
    size: [f32; 2],
    rendered_prev_frame: bool,
}

#[derive(Debug, Default)]
struct Windows {
    by_id: BTreeMap<String, Placement>,
    /// In the order they first appeared, which breaks ties in the stack order
    by_anchor: HashMap<WindowAnchor, Vec<String>>,
    rendered_this_frame: Vec<String>,
}

impl Windows {
    fn position(
        &mut self,
        id: &str,
        anchor: WindowAnchor,
        stack_order: i32,
        ui: &imgui::Ui,
    ) -> [f32; 2] {
        let placement = self.by_id.entry(id.to_string()).or_insert_with(|| {
            self.by_anchor
                .entry(anchor)
                .or_default()
                .push(id.to_string());
            Placement {
                stack_order,
                size: [0.0, 0.0],
                rendered_prev_frame: false,
            }
        });
        placement.stack_order = stack_order;
        let size = placement.size;

        let viewport = ui.io().display_size;
        let mut x = match anchor.horizontal {
            HorizontalAnchor::Left => 0.0,
            HorizontalAnchor::Center => (viewport[0] - size[0]) / 2.0,
            HorizontalAnchor::Right => viewport[0] - size[0],
        };
        let mut y = match anchor.vertical {
            VerticalAnchor::Top => 0.0,
            VerticalAnchor::Center => (viewport[1] - size[1]) / 2.0,
            VerticalAnchor::Bottom => viewport[1] - size[1],
        };

        // Windows closer to the edge push this one towards the center: sideways on
        // the sides, vertically at the top and bottom
        let mut stack: Vec<(usize, &String)> = self.by_anchor[&anchor].iter().enumerate().collect();
        stack.sort_by_key(|(index, other)| (self.by_id[*other].stack_order, *index));
        for (_, other) in stack {
            if other == id {
                break;
            }
            let other = &self.by_id[other];
            if !other.rendered_prev_frame {
                continue;
            }
            match (anchor.horizontal, anchor.vertical) {
                (HorizontalAnchor::Left, _) => x += other.size[0],
                (HorizontalAnchor::Right, _) => x -= other.size[0],
                (HorizontalAnchor::Center, VerticalAnchor::Top) => y += other.size[1],
                (HorizontalAnchor::Center, VerticalAnchor::Bottom) => y -= other.size[1],
                (HorizontalAnchor::Center, VerticalAnchor::Center) => {}
            }
        }

        [x, y]
    }
}

/// Lays out windows anchored to the edges of the screen, stacking those that share
/// an anchor. A cheap handle: clones share the same windows, so a window can be
/// built while the `GuiState` it came from is borrowed by its contents.
#[derive(Debug, Clone, Default)]
pub struct WindowManager {
    windows: Rc<RefCell<Windows>>,
}

impl WindowManager {
    pub fn new() -> Self {
        Self::default()
    }

    /// The label's ID part (after `###`) identifies the window, so its title can change
    pub fn window(
        &self,
        label: impl Into<String>,
        anchor: &WindowAnchor,
    ) -> AnchoredWindowBuilder<'static> {
        AnchoredWindowBuilder {
            manager: self.clone(),
            label: label.into(),
            anchor: *anchor,
            size: AUTO_RESIZE,
            flags: WindowFlags::empty(),
            stack_order: 0,
            opened: None,
        }
    }

    pub fn new_frame(&self) {
        let mut windows = self.windows.borrow_mut();
        let rendered = std::mem::take(&mut windows.rendered_this_frame);
        for (id, placement) in windows.by_id.iter_mut() {
            placement.rendered_prev_frame = rendered.contains(id);
        }
    }
}

pub struct AnchoredWindowBuilder<'a> {
    manager: WindowManager,
    label: String,
    anchor: WindowAnchor,
    size: [f32; 2],
    flags: WindowFlags,
    stack_order: i32,
    opened: Option<&'a mut bool>,
}

impl<'a> AnchoredWindowBuilder<'a> {
    /// `AUTO_RESIZE` (the default) for either side to fit the contents
    pub fn size(mut self, size: [f32; 2]) -> Self {
        self.size = size;
        self
    }

    pub fn flags(mut self, flags: WindowFlags) -> Self {
        self.flags = flags;
        self
    }

    /// Lower orders sit closer to the edge than higher ones at the same anchor.
    /// Equal orders go by which window appeared first.
    pub fn stack_order(mut self, stack_order: i32) -> Self {
        self.stack_order = stack_order;
        self
    }

    /// Gives the window a close button
    pub fn opened<'b>(self, opened: &'b mut bool) -> AnchoredWindowBuilder<'b> {
        AnchoredWindowBuilder {
            manager: self.manager,
            label: self.label,
            anchor: self.anchor,
            size: self.size,
            flags: self.flags,
            stack_order: self.stack_order,
            opened: Some(opened),
        }
    }

    pub fn build<R>(self, ui: &imgui::Ui, contents: impl FnOnce() -> R) -> Option<R> {
        if self.opened.as_deref() == Some(&false) {
            return None;
        }

        let id = match self.label.split_once("###") {
            Some((_, id)) => id.to_string(),
            None => self.label.clone(),
        };
        let position =
            self.manager
                .windows
                .borrow_mut()
                .position(&id, self.anchor, self.stack_order, ui);

        let mut window = ui
            .window(&self.label)
            .flags(self.flags)
            .position(position, Condition::Always)
            .size(self.size, Condition::Always)
            .movable(false);
        if let Some(opened) = self.opened {
            window = window.opened(opened);
        }

        let mut size = None;
        let result = window.build(|| {
            size = Some(ui.window_size());
            contents()
        });

        if let Some(size) = size {
            let mut windows = self.manager.windows.borrow_mut();
            if let Some(placement) = windows.by_id.get_mut(&id) {
                placement.size = size;
            }
            windows.rendered_this_frame.push(id);
        }
        result
    }
}
