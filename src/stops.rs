use std::collections::HashMap;

use smol_str::SmolStr;
use svg::node::{
    element::{Circle, Group, Text},
    Node,
};

use crate::{
    error::{Error, MathError, Result},
    values::{Point, Value},
};

/// A stop.
#[derive(Debug, serde::Serialize)]
pub struct Stop {
    /// Location of the stop
    pub point: Point,
    /// Styles applying to the stop
    pub styles: Vec<SmolStr>,
    /// Type of marker to use for the stop
    pub marker_type: SmolStr,
    /// The parameters for the marker
    pub marker_parameters: HashMap<SmolStr, Value>,
    /// The input line the stop is defined on
    pub input_line: usize,
}

impl Stop {
    pub fn to_svg(&self) -> Result<Group> {
        let mut group = Group::new().set(
            "class",
            format!("stop {} {}", self.marker_type, self.styles.join(" ")),
        );
        match &*self.marker_type {
            "circle" => {
                let radius = self.get_parameter_typed::<f64>("r")?;
                let circ = Circle::new()
                    .set("cx", self.point.0)
                    .set("cy", self.point.1)
                    .set("r", radius);
                group.append(circ);
            }
            "text" => {
                let text = self.get_parameter_typed::<&str>("text")?;
                let anchor = self
                    .get_optional_parameter_typed::<Anchor>("anchor")?
                    .unwrap_or_default();
                let angle = self
                    .get_optional_parameter_typed::<f64>("angle")?
                    .unwrap_or(0.0);
                let (baseline, anchor_fraction) = anchor.vertical_anchor();
                let breaks = text.matches('\n').count();
                let anchor_line = breaks as f64 * anchor_fraction;
                let transform = format!("rotate({} {} {})", angle, self.point.0, self.point.1);

                // Position each line relative to the same anchor, including any blank lines.
                for (i, line) in text.split('\n').enumerate() {
                    let mut text_el = Text::new(line.strip_suffix('\r').unwrap_or(line))
                        .set("x", self.point.0)
                        .set("y", self.point.1)
                        .set("text-anchor", anchor.horizontal_anchor())
                        .set("dominant-baseline", baseline)
                        .set("transform", transform.as_str());
                    if breaks > 0 {
                        let dy = (i as f64 - anchor_line) * 1.2;
                        text_el.assign("dy", format!("{dy:.1}em"));
                    }
                    group.append(text_el);
                }
            }
            // TODO(#16): more marker types?
            // TODO(#17): user-defined marker types?
            _ => {
                return Err(Error::UndefinedStopMarker {
                    name: self.marker_type.clone(),
                    line: self.input_line,
                })
            }
        }
        Ok(group)
    }

    fn get_parameter(&self, arg: &'static str) -> Result<&Value> {
        self.marker_parameters
            .get(arg)
            .ok_or_else(|| Error::MissingMarkerArg {
                marker: self.marker_type.clone(),
                arg,
                line: self.input_line,
            })
    }

    fn get_parameter_typed<'a, T>(&'a self, arg: &'static str) -> Result<T>
    where
        T: TryFrom<&'a Value, Error = MathError>,
    {
        self.get_parameter(arg)
            .and_then(|val| T::try_from(val).map_err(|err| self.invalid_arg_error(arg, err)))
    }

    fn get_optional_parameter_typed<'a, T>(&'a self, arg: &'static str) -> Result<Option<T>>
    where
        T: TryFrom<&'a Value, Error = MathError>,
    {
        self.marker_parameters
            .get(arg)
            .map(|val| T::try_from(val).map_err(|err| self.invalid_arg_error(arg, err)))
            .transpose()
    }

    fn invalid_arg_error(&self, arg: &'static str, error: MathError) -> Error {
        Error::InvalidMarkerArg {
            marker: self.marker_type.clone(),
            arg,
            line: self.input_line,
            error,
        }
    }
}

macro_rules! anchor_enum {
    ($(#[$attrs:meta])*
     $vis:vis enum $ty_name:ident {
         $($(#[$var_attrs:meta])* $parse:literal => $variant:ident),* $(,)?
    }) => {
        $(#[$attrs])*
        $vis enum $ty_name {
            $($(#[$var_attrs])* $variant,)*
        }

        impl $ty_name {
            $vis const VARIANTS: &'static [&'static str] = &[$($parse,)*];
        }

        impl<'a> TryFrom<&'a str> for $ty_name {
            type Error = UnknownAnchor<'a>;

            fn try_from(s: &'a str) -> Result<Self, Self::Error> {
                match s {
                    $($parse => Ok(Self::$variant),)*
                    actual => Err(UnknownAnchor {
                        actual,
                        expected: Self::VARIANTS,
                    }),
                }
            }
        }
    };
}

anchor_enum! {
    #[derive(Copy, Clone, Debug, Default)]
    pub enum Anchor {
        #[default]
        "bottom-left" => BottomLeft,
        "bottom" => Bottom,
        "bottom-right" => BottomRight,
        "left" => Left,
        "center" => Center,
        "right" => Right,
        "top-left" => TopLeft,
        "top" => Top,
        "top-right" => TopRight,
    }
}

impl Anchor {
    pub fn horizontal_anchor(self) -> &'static str {
        match self {
            Self::BottomLeft | Self::Left | Self::TopLeft => "start",
            Self::Bottom | Self::Center | Self::Top => "middle",
            Self::BottomRight | Self::Right | Self::TopRight => "end",
        }
    }

    /// The SVG baseline and its position between the first and last lines.
    pub fn vertical_anchor(self) -> (&'static str, f64) {
        match self {
            Self::BottomLeft | Self::Bottom | Self::BottomRight => ("alphabetic", 1.0),
            Self::Left | Self::Center | Self::Right => ("central", 0.5),
            Self::TopLeft | Self::Top | Self::TopRight => ("hanging", 0.0),
        }
    }
}

impl TryFrom<&'_ Value> for Anchor {
    type Error = MathError;

    fn try_from(value: &Value) -> Result<Self, Self::Error> {
        <&str>::try_from(value)?
            .try_into()
            .map_err(|e: UnknownAnchor| MathError::Domain(e.to_string()))
    }
}

#[derive(Debug, thiserror::Error)]
#[error("Unknown anchor value: {actual} (expected one of {expected:?})")]
pub struct UnknownAnchor<'a> {
    actual: &'a str,
    expected: &'static [&'static str],
}

#[cfg(test)]
mod tests {
    use super::*;
    use test_case::test_case;

    fn label(text: &str, anchor: &str) -> Group {
        Stop {
            point: Point(10.0, 20.0),
            styles: vec![],
            marker_type: "text".into(),
            marker_parameters: HashMap::from([
                ("text".into(), Value::String(text.to_owned().into())),
                ("anchor".into(), Value::String(anchor.to_owned().into())),
                ("angle".into(), Value::Number(30.0)),
            ]),
            input_line: 1,
        }
        .to_svg()
        .unwrap()
    }

    #[test_case("top-left", "start", "hanging", ["0.0em", "1.2em"])]
    #[test_case("center", "middle", "central", ["-0.6em", "0.6em"])]
    #[test_case("bottom-right", "end", "alphabetic", ["-1.2em", "0.0em"])]
    fn multiline_label(anchor: &str, align: &str, baseline: &str, offsets: [&str; 2]) {
        let group = label("Grand Central\r\nEast", anchor);
        assert_eq!(
            group.to_string(),
            label("Grand Central\nEast", anchor).to_string()
        );
        let lines = group.get_children();
        assert_eq!(lines.len(), 2);
        for (i, line) in lines.iter().enumerate() {
            let svg = line.to_string();
            assert!(svg.contains(["Grand Central", "East"][i]));
            assert!(svg.contains(&format!(r#"text-anchor="{align}""#)));
            assert!(svg.contains(&format!(r#"dominant-baseline="{baseline}""#)));
            assert!(svg.contains(&format!(r#"dy="{}""#, offsets[i])));
            assert!(svg.contains(r#"transform="rotate(30 10 20)""#));
        }
    }

    #[test]
    fn blank_line_takes_up_space() {
        let group = label("North\n\nSouth", "top");
        let last = group.get_children().last().unwrap().to_string();
        assert!(last.contains("South"));
        assert!(last.contains(r#"dy="2.4em""#));
    }

    #[test]
    fn single_line_keeps_its_original_position() {
        let svg = label("A & B", "center").to_string();
        assert!(svg.contains("A &amp; B"));
        assert!(!svg.contains("dy="));
    }
}
