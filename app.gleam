//// Animator -- an application for program-generated drawings.

import builtins
import data
import drawing
import editor
import errors
import examples
import gleam/float
import gleam/int
import gleam/list
import gleam/result
import gleam/string
import lustre
import lustre/attribute as attr
import lustre/effect.{type Effect}
import lustre/element.{type Element}
import lustre/element/html
import lustre/event
import parser
import render
import shape.{type Path, type Point, Line, Path, Point}

/// Your app's public address, once you've deployed it in Problem 13, such as
/// "https://your-username.github.io/animator/".
pub const public_url =
  "https://drive.google.com/drive/folders/1imgLsXeMQN6zXJHCgxrBe6KRpBs-zcWD?usp=sharing"

/// Set to True if you would like your app's URL included in the course gallery.
pub const include_app_in_gallery = False

/// A link to your video from Problem 14, which anyone with the link can watch.
pub const video_url = ""

/// Set to True if you would like your video included in the course gallery.
pub const include_video_in_gallery = False

const storage_key = "animator_library_v1"

const default_code =
  "fn draw(shape_slider: Int) -> List(Path) {\n  [Path(Line(Point(0, 0), Point(100, 100)), 0, 10, 2)]\n}\n"

const pi = 3.141592653589793

const two_pi = 6.283185307179586

// ── Model ──────────────────────────────────────────────────────────────────────

pub type Model {
  Model(
    source: String,
    code_open: Bool,
    output: String,
    shape_slider: Int,
    speed: Float,
    default_color: String,
    drawings: List(#(String, String)),
    current: String,
  )
}

pub type Msg {
  SetCode(String)
  ToggleCode
  SetShapeSlider(Int)
  SetSpeed(Float)
  SetDefaultColor(String)
  SelectDrawing(String)
  NewDrawing
}

// ── Storage Helpers ────────────────────────────────────────────────────────────

fn escape_field(s: String) -> String {
  s
  |> string.replace("%", "%25")
  |> string.replace("\n", "%0A")
  |> string.replace("\t", "%09")
}

fn unescape_field(s: String) -> String {
  s
  |> string.replace("%09", "\t")
  |> string.replace("%0A", "\n")
  |> string.replace("%25", "%")
}

fn encode_library(
  drawings: List(#(String, String)),
  current: String,
) -> String {
  let encoded_items =
    list.map(drawings, fn(entry) {
      let #(name, src) = entry
      escape_field(name) <> "\t" <> escape_field(src)
    })
  escape_field(current) <> "\n" <> string.join(encoded_items, "\n")
}

fn decode_library(
  raw: String,
) -> Result(#(List(#(String, String)), String), Nil) {
  let lines = string.split(raw, "\n")
  case lines {
    [] -> Error(Nil)
    [current_raw, ..rest] -> {
      let current = unescape_field(current_raw)
      let items =
        list.filter_map(rest, fn(line) {
          case line {
            "" -> Error(Nil)
            _ ->
              case string.split_once(line, "\t") {
                Ok(#(name_enc, src_enc)) ->
                  Ok(#(unescape_field(name_enc), unescape_field(src_enc)))
                Error(_) -> Error(Nil)
              }
          }
        })
      case items {
        [] -> Error(Nil)
        [#(first_name, _), ..] -> {
          let active = case
            list.any(items, fn(item) {
              let #(n, _) = item
              n == current
            })
          {
            True -> current
            False -> first_name
          }
          Ok(#(items, active))
        }
      }
    }
  }
}

fn load_library() -> #(List(#(String, String)), String, String) {
  let fallback = case examples.all {
    [#(first_name, first_src), ..] -> #(examples.all, first_name, first_src)
    [] -> #([#("Default", default_code)], "Default", default_code)
  }

  case data.storage_get(storage_key) {
    Ok(raw) ->
      case decode_library(raw) {
        Ok(#(drawings, active)) -> {
          let src = case
            list.find(drawings, fn(d) {
              let #(n, _) = d
              n == active
            })
          {
            Ok(#(_, s)) -> s
            Error(_) -> fallback.2
          }
          #(drawings, active, src)
        }
        Error(_) -> fallback
      }
    Error(_) -> fallback
  }
}

fn save_library(drawings: List(#(String, String)), current: String) -> Nil {
  data.storage_set(storage_key, encode_library(drawings, current))
}

// ── Extension: Polygon & Color Helpers ─────────────────────────────────────────

fn int_range(start: Int, end: Int) -> List(Int) {
  case start > end {
    True -> []
    False -> [start, ..int_range(start + 1, end)]
  }
}

fn normalize_angle(angle: Float) -> Float {
  let wrapped = angle -. two_pi *. int.to_float(float.truncate(angle /. two_pi))
  case wrapped >. pi {
    True -> wrapped -. two_pi
    False ->
      case wrapped <. { 0.0 -. pi } {
        True -> wrapped +. two_pi
        False -> wrapped
      }
  }
}

fn sin_approx(x: Float) -> Float {
  let a = normalize_angle(x)
  let x2 = a *. a
  let x3 = x2 *. a
  let x5 = x3 *. x2
  let x7 = x5 *. x2
  a -. x3 /. 6.0 +. x5 /. 120.0 -. x7 /. 5040.0
}

fn cos_approx(x: Float) -> Float {
  sin_approx(pi /. 2.0 -. x)
}

pub fn polygon_paths(
  center: Point,
  radius: Float,
  sides: Int,
  rotation_deg: Float,
  start_time: Float,
  duration: Float,
  stroke_width: Float,
) -> List(Path) {
  let safe_sides = case sides < 3 {
    True -> 3
    False -> sides
  }
  let base_rad = rotation_deg *. pi /. 180.0
  let step_rad = two_pi /. int.to_float(safe_sides)

  let vertex_at = fn(i: Int) -> Point {
    let angle = base_rad +. int.to_float(i) *. step_rad
    let vx = center.x +. radius *. cos_approx(angle)
    let vy = center.y +. radius *. sin_approx(angle)
    Point(vx, vy)
  }

  let indices = int_range(0, safe_sides - 1)
  list.map(indices, fn(i) {
    let next_i = case int.modulo(i + 1, safe_sides) {
      Ok(rem) -> rem
      Error(_) -> 0
    }
    Path(
      Line(vertex_at(i), vertex_at(next_i)),
      start_time,
      duration,
      stroke_width,
    )
  })
}

fn sanitize_color(raw: String, fallback: String) -> String {
  let trimmed = string.trim(raw)
  case trimmed {
    "" -> fallback
    _ -> trimmed
  }
}

// ── Init ───────────────────────────────────────────────────────────────────────

pub fn init(_flags: Nil) -> #(Model, Effect(Msg)) {
  let #(drawings, current, initial_source) = load_library()
  let initial_model =
    Model(
      source: initial_source,
      code_open: True,
      output: "",
      shape_slider: 10,
      speed: 1.0,
      default_color: "#1f2937",
      drawings: drawings,
      current: current,
    )

  #(
    initial_model,
    effect.batch([
      editor.mount(initial_source, SetCode),
      effect.from(fn(dispatch) { dispatch(SetCode(initial_source)) }),
    ]),
  )
}

// Parse and evaluate a draw function at the given shape-slider value, returning
// the rendered paths on success, or a human-readable message on failure.
fn run_source(shape_slider: Int, source: String) -> Result(List(Path), String) {
  case parser.parse_program(source, builtins.global_frame()) {
    Error(msg) -> Error(msg)
    Ok(program) ->
      drawing.try_draw(shape_slider, program)
      |> result.map_error(errors.error_message)
  }
}

fn evaluate_and_render(
  model: Model,
  shape_slider: Int,
  source: String,
  drawings: List(#(String, String)),
  current: String,
  default_color: String,
) -> Model {
  let active_color = sanitize_color(default_color, "black")
  case run_source(shape_slider, source) {
    Ok(paths) -> {
      let render_paths =
        list.map(paths, fn(path) { render.render_path(path, active_color) })
      render.reset_clock()
      render.set_drawing(render_paths)
      Model(
        ..model,
        source: source,
        output: string.inspect(paths),
        shape_slider: shape_slider,
        default_color: default_color,
        drawings: drawings,
        current: current,
      )
    }
    Error(msg) -> {
      render.set_drawing([])
      Model(
        ..model,
        source: source,
        output: msg,
        shape_slider: shape_slider,
        default_color: default_color,
        drawings: drawings,
        current: current,
      )
    }
  }
}

// ── Update ─────────────────────────────────────────────────────────────────────

pub fn update(model: Model, msg: Msg) -> #(Model, Effect(Msg)) {
  case msg {
    ToggleCode -> #(Model(..model, code_open: !model.code_open), effect.none())

    SetShapeSlider(value) -> {
      let next_model =
        evaluate_and_render(
          model,
          value,
          model.source,
          model.drawings,
          model.current,
          model.default_color,
        )
      #(next_model, effect.none())
    }

    SetSpeed(rate) -> {
      render.set_speed(rate)
      #(Model(..model, speed: rate), effect.none())
    }

    SetDefaultColor(color) -> {
      let next_model =
        evaluate_and_render(
          model,
          model.shape_slider,
          model.source,
          model.drawings,
          model.current,
          color,
        )
      #(next_model, effect.none())
    }

    NewDrawing -> {
      let name = string.trim(data.prompt_drawing_name())
      case name == "" {
        True -> #(model, effect.none())
        False -> {
          let new_drawings = [#(name, default_code), ..model.drawings]
          save_library(new_drawings, name)
          let next_model =
            evaluate_and_render(
              model,
              model.shape_slider,
              default_code,
              new_drawings,
              name,
              model.default_color,
            )
          #(next_model, editor.mount(default_code, SetCode))
        }
      }
    }

    SelectDrawing(name) -> {
      let found =
        list.find(model.drawings, fn(d) {
          let #(n, _) = d
          n == name
        })
      case found {
        Ok(#(_, source)) -> {
          save_library(model.drawings, name)
          let next_model =
            evaluate_and_render(
              model,
              model.shape_slider,
              source,
              model.drawings,
              name,
              model.default_color,
            )
          #(next_model, editor.mount(source, SetCode))
        }
        Error(_) -> #(model, effect.none())
      }
    }

    SetCode(text) -> {
      let updated_drawings =
        list.map(model.drawings, fn(d) {
          let #(name, source) = d
          case name == model.current {
            True -> #(name, text)
            False -> #(name, source)
          }
        })
      save_library(updated_drawings, model.current)
      let next_model =
        evaluate_and_render(
          model,
          model.shape_slider,
          text,
          updated_drawings,
          model.current,
          model.default_color,
        )
      #(next_model, effect.none())
    }
  }
}

// ── View ───────────────────────────────────────────────────────────────────────

pub fn view(model: Model) -> Element(Msg) {
  let app_class = case model.code_open {
    True -> "app"
    False -> "app code-hidden"
  }
  html.div([attr.class(app_class)], [
    html.div([attr.class("code-col")], [
      editor.view_panel(ToggleCode),
    ]),
    view_anim(model),
  ])
}

fn view_anim(model: Model) -> Element(Msg) {
  html.div([attr.class("canvas-area")], [
    view_reveal_code(model),
    html.div([], [
      html.select(
        [
          attr.attribute("data-test-id", "drawing-select"),
          event.on_change(SelectDrawing),
        ],
        list.map(model.drawings, fn(drawing) {
          let #(name, _) = drawing
          html.option(
            [attr.value(name), attr.selected(name == model.current)],
            name,
          )
        }),
      ),
      html.button([event.on_click(NewDrawing)], [html.text("New Drawing")]),
      html.input([
        attr.type_("range"),
        attr.attribute("data-test-id", "shape-slider"),
        attr.min("0"),
        attr.max("100"),
        attr.value(int.to_string(model.shape_slider)),
        event.on_input(fn(raw) {
          case int.parse(raw) {
            Ok(v) -> SetShapeSlider(v)
            Error(_) -> SetShapeSlider(model.shape_slider)
          }
        }),
      ]),
      html.input([
        attr.type_("range"),
        attr.attribute("data-test-id", "speed-slider"),
        attr.min("-3"),
        attr.max("3"),
        attr.step("0.1"),
        attr.value(float.to_string(model.speed)),
        event.on_input(fn(raw) {
          let parsed = case float.parse(raw) {
            Ok(r) -> Ok(r)
            Error(_) ->
              case int.parse(raw) {
                Ok(i) -> Ok(int.to_float(i))
                Error(_) -> Error(Nil)
              }
          }
          case parsed {
            Ok(r) -> SetSpeed(r)
            Error(_) -> SetSpeed(model.speed)
          }
        }),
      ]),
      html.input([
        attr.type_("text"),
        attr.attribute("data-test-id", "default-color-input"),
        attr.placeholder("Default color (e.g. #2563eb or coral)"),
        attr.value(model.default_color),
        event.on_input(SetDefaultColor),
      ]),
    ]),
    html.canvas([
      attr.id("animation-canvas"),
      attr.class("canvas"),
    ]),
    html.pre([attr.class("output")], [html.text(model.output)]),
  ])
}

fn view_reveal_code(model: Model) -> Element(Msg) {
  case model.code_open {
    True -> element.none()
    False ->
      html.button(
        [
          attr.class("icon-btn reveal-code"),
          attr.attribute("title", "Show code"),
          event.on_click(ToggleCode),
        ],
        [html.text("⟩")],
      )
  }
}

// ── Main ───────────────────────────────────────────────────────────────────────

pub fn main() -> Nil {
  let app = lustre.application(init, update, view)
  let assert Ok(_) = lustre.start(app, "#app", Nil)
  Nil
}
