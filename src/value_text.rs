//! Values in the text `(string x)` writes, read back by `parse`: easl's own
//! literal syntax (`(Settings [(vec2f 0. 1.)] 3u)`, `(Some "name")`, `None`),
//! read with the language's S-expression parser and directed by the type
//! being read. Names are written bare, as the last segment of a type's or
//! variant's internal name, and read with any qualification (`Shape/Circle`
//! reads as `Circle`), since the type says which definition is meant.
//! Reading is lenient where the type decides: any spelling of a number of
//! the expected type, `[...]` for sized and runtime-sized arrays alike, a
//! vector constructor given one component for all of them, and whitespace
//! and comments anywhere.

use std::collections::HashMap;
use std::ops::Range;

use fsexp::syntax::EncloserOrOperator;
use fsexp::{ParseError, ParseErrorKind, RelatedPosition, RelatedPositionKind};

use crate::compiler::enums::Enum;
use crate::compiler::modules::display_name;
use crate::compiler::program::NameContext;
use crate::compiler::structs::Struct;
use crate::compiler::types::Type;
use crate::interpreter::Value;
use crate::literal::{lenient_scalar_word, type_source};
use crate::parse::{
  EaslTree, Encloser, parse_easl_without_comments, unescape_string_literal,
};

/// The name `string` writes for a struct's values: a vector's or matrix's
/// type alias (`vec2f`, `mat3x3f`), otherwise the struct's own name.
pub(crate) fn written_struct_name(s: &Struct) -> String {
  let suffix = |t: Type| match t {
    Type::F32 => "f",
    Type::I32 => "i",
    Type::U32 => "u",
    Type::Bool => "b",
    _ => "",
  };
  match &*s.name {
    "vec2" | "vec3" | "vec4" => {
      format!(
        "{}{}",
        s.name,
        suffix(s.fields[0].field_type.unwrap_known())
      )
    }
    name if Type::Struct(s.clone()).matrix_dimensions().is_some() => {
      format!("{name}{}", suffix(s.fields[0].field_type.unwrap_known()))
    }
    name => display_name(name).to_string(),
  }
}

/// The written form of the one value of a unitlike type (an empty struct,
/// a struct or fixed array of unitlike values, an enum with one unitlike
/// variant), which holds no data, so its type alone gives it. `None` for a
/// type that isn't unitlike.
pub(crate) fn written_unitlike(t: &Type) -> Option<String> {
  if matches!(t, Type::Function(_) | Type::BoxedFunction(_))
    || !t.is_unitlike(&mut NameContext::empty())
  {
    return None;
  }
  Some(match t {
    Type::Struct(s) => written_application(
      &written_struct_name(s),
      s.fields
        .iter()
        .map(|field| written_unitlike(&field.field_type.unwrap_known())),
    )?,
    Type::Enum(e) => {
      let variant = e.variants.first()?;
      let name = display_name(&variant.name);
      match variant.inner_type.unwrap_known() {
        _ if e.is_unit_variant(0) => name.to_string(),
        Type::Struct(s) if variant.several_values => written_application(
          name,
          s.fields
            .iter()
            .map(|field| written_unitlike(&field.field_type.unwrap_known())),
        )?,
        payload => written_application(
          name,
          std::iter::once(written_unitlike(&payload)),
        )?,
      }
    }
    Type::Array(size, element) => {
      let count = size
        .as_ref()
        .and_then(|size| size.as_literal())
        .unwrap_or(0);
      let element = written_unitlike(&element.unwrap_known())?;
      format!("[{}]", vec![element; count as usize].join(" "))
    }
    _ => "()".to_string(),
  })
}

/// `(head arg …)`, or `(head)` with no arguments.
fn written_application(
  head: &str,
  args: impl Iterator<Item = Option<String>>,
) -> Option<String> {
  let args = args.collect::<Option<Vec<String>>>()?;
  Some(if args.is_empty() {
    format!("({head})")
  } else {
    format!("({head} {})", args.join(" "))
  })
}

/// How `string` and `print` write a string inside a value: quoted, with
/// only what would end the literal early escaped (a newline stays one, so
/// printed text keeps its lines).
pub(crate) fn written_string(text: &str) -> String {
  format!("\"{}\"", text.replace('\\', "\\\\").replace('"', "\\\""))
}

/// Whether a written name names `expected`: its last segment does.
fn names(written: &str, expected: &str) -> bool {
  display_name(written) == display_name(expected)
}

/// The value of type `t` that `text` writes, or why it writes none. A
/// `String` is its text, as `(string s)` writes it; anything else is one
/// form, whose strings are quoted.
pub(crate) fn read_value(text: &str, t: &Type) -> Result<Value, String> {
  if *t == Type::String {
    return Ok(Value::String(text.to_string()));
  }
  let document = parse_easl_without_comments(text);
  if !document.parsing_failures.is_empty() {
    return Err(
      document
        .parsing_failures
        .iter()
        .map(|error| why_unparsed(error, text))
        .collect::<Vec<_>>()
        .join("; "),
    );
  }
  match &document.syntax_trees[..] {
    [] => Err("it's empty".to_string()),
    [tree] => read(tree, t),
    trees => Err(format!(
      "it holds {} values where one was expected",
      trees.len()
    )),
  }
}

/// Why `text` doesn't parse, as `error` says, with places named by line and
/// column: the text's own line breaks may be gone from the message.
fn why_unparsed(error: &ParseError, text: &str) -> String {
  let at = |pos: &Range<usize>| {
    let before = &text[..pos.start];
    let line = before.matches('\n').count() + 1;
    let column = before.rsplit('\n').next().unwrap().chars().count() + 1;
    format!("line {line}, column {column}")
  };
  let here = at(&error.pos);
  match (&error.kind, &error.related) {
    (ParseErrorKind::EndOfTextWithOpenEncloser(opener), related) => {
      let hint = related.as_ref().map_or(String::new(), |related| {
        format!(" (is a closer missing before {}?)", at(&related.pos))
      });
      format!("its `{opener}` at {here} is never closed{hint}")
    }
    (
      ParseErrorKind::UnexpectedCloser(closer),
      Some(RelatedPosition {
        pos,
        kind: RelatedPositionKind::StillOpen(opener),
      }),
    ) => format!(
      "its `{closer}` at {here} doesn't close the `{opener}` at {}",
      at(pos)
    ),
    (ParseErrorKind::UnexpectedCloser(closer), _) => {
      format!("its `{closer}` at {here} closes nothing")
    }
    (ParseErrorKind::OperatorMissingLeftArgument(operator), _) => {
      format!("its `{operator}` at {here} has nothing before it")
    }
    (ParseErrorKind::OperatorMissingRightArgument(operator), _) => {
      format!("its `{operator}` at {here} has nothing after it")
    }
  }
}

/// How an error names a tree it couldn't read.
fn shown(tree: &EaslTree) -> String {
  match tree {
    EaslTree::Leaf(_, text) => format!("`{text}`"),
    EaslTree::Inner((_, encloser), children) => match encloser {
      EncloserOrOperator::Encloser(Encloser::Square) => "`[…]`".to_string(),
      EncloserOrOperator::Encloser(Encloser::Quote) => "a string".to_string(),
      _ => match children.first() {
        Some(EaslTree::Leaf(_, head)) => format!("`({head} …)`"),
        _ => "a list".to_string(),
      },
    },
  }
}

fn is_encloser(tree: &EaslTree, expected: Encloser) -> bool {
  matches!(tree, EaslTree::Inner((_, EncloserOrOperator::Encloser(encloser)), _)
    if *encloser == expected)
}

fn children(tree: &EaslTree) -> &[EaslTree] {
  match tree {
    EaslTree::Inner(_, children) => children,
    EaslTree::Leaf(_, _) => &[],
  }
}

fn read(tree: &EaslTree, t: &Type) -> Result<Value, String> {
  match t {
    Type::F32 | Type::I32 | Type::U32 | Type::Bool => {
      let EaslTree::Leaf(_, text) = tree else {
        return Err(format!(
          "expected a `{}`, found {}",
          type_source(t),
          shown(tree)
        ));
      };
      let word = lenient_scalar_word(text, t).ok_or_else(|| {
        format!("{} isn't a `{}`", shown(tree), type_source(t))
      })?;
      Ok(Value::from_vm_words(t, &[word]))
    }
    Type::Unit => {
      if is_encloser(tree, Encloser::Parens) && children(tree).is_empty() {
        Ok(Value::Unit)
      } else {
        Err(format!("expected `()`, found {}", shown(tree)))
      }
    }
    Type::String => {
      if !is_encloser(tree, Encloser::Quote) {
        return Err(format!("expected a quoted string, found {}", shown(tree)));
      }
      let raw = match children(tree) {
        [] => "",
        [EaslTree::Leaf(_, raw)] => raw,
        _ => return Err("the string isn't valid".to_string()),
      };
      unescape_string_literal(raw)
        .map(Value::String)
        .map_err(|error| format!("the string isn't valid: {error}"))
    }
    Type::Array(Some(size), element) => {
      if !is_encloser(tree, Encloser::Square) {
        return Err(format!("expected `[…]`, found {}", shown(tree)));
      }
      let items = children(tree);
      if let Some(count) = size.as_literal()
        && items.len() != count as usize
      {
        return Err(format!(
          "the array holds {count} elements, but the text gives {}",
          items.len()
        ));
      }
      let element = element.unwrap_known();
      Ok(Value::Array(
        items
          .iter()
          .map(|item| read(item, &element))
          .collect::<Result<_, _>>()?,
      ))
    }
    Type::Struct(s) => read_struct(tree, t, s),
    Type::Enum(e) => read_enum(tree, e),
    _ => Err(format!("`{}` values can't be read", type_source(t))),
  }
}

fn read_struct(tree: &EaslTree, t: &Type, s: &Struct) -> Result<Value, String> {
  let name = written_struct_name(s);
  let (head, args) = match children(tree).split_first() {
    Some((EaslTree::Leaf(_, head), args))
      if is_encloser(tree, Encloser::Parens) && names(head, &name) =>
    {
      (head, args)
    }
    _ => return Err(format!("expected `({name} …)`, found {}", shown(tree))),
  };
  if let Some((columns, rows)) = t.matrix_dimensions() {
    let scalar = s.fields[0].field_type.unwrap_known();
    if args.len() != columns {
      return Err(format!(
        "`{head}` has {columns} columns, but the text gives {}",
        args.len()
      ));
    }
    let column_type = format!("vec{rows}{}", &name[name.len() - 1..]);
    let mut words = vec![];
    for column in args {
      let components = match children(column).split_first() {
        Some((EaslTree::Leaf(_, head), components))
          if is_encloser(column, Encloser::Parens)
            && names(head, &column_type) =>
        {
          components
        }
        _ => {
          return Err(format!(
            "expected a column `({column_type} …)`, found {}",
            shown(column)
          ));
        }
      };
      if components.len() != rows {
        return Err(format!(
          "a `{column_type}` column has {rows} components, but the text \
           gives {}",
          components.len()
        ));
      }
      for component in components {
        words.extend(read(component, &scalar)?.to_vm_words(&scalar));
      }
    }
    return Ok(Value::from_vm_words(t, &words));
  }
  let field_types: Vec<Type> = s
    .fields
    .iter()
    .map(|field| field.field_type.unwrap_known())
    .collect();
  // A vector constructor given one component fills every component, as
  // the constructor itself does.
  let splat = args.len() == 1
    && field_types.len() > 1
    && Type::Struct(s.clone()).vector_element_type().is_some();
  if !splat && args.len() != field_types.len() {
    return Err(format!(
      "`{head}` has {} fields, but the text gives {}",
      field_types.len(),
      args.len()
    ));
  }
  let mut fields = HashMap::new();
  for (index, (field, field_type)) in
    s.fields.iter().zip(field_types.iter()).enumerate()
  {
    let arg = &args[if splat { 0 } else { index }];
    fields.insert(field.name.clone(), read(arg, field_type)?);
  }
  Ok(Value::Struct(fields))
}

fn read_enum(tree: &EaslTree, e: &Enum) -> Result<Value, String> {
  let (written, args) = match tree {
    EaslTree::Leaf(_, written) => (written, &[][..]),
    _ if is_encloser(tree, Encloser::Parens) => match children(tree) {
      [EaslTree::Leaf(_, written), args @ ..] => (written, args),
      _ => {
        return Err(format!(
          "expected a variant of `{}`, found {}",
          display_name(&e.name),
          shown(tree)
        ));
      }
    },
    _ => {
      return Err(format!(
        "expected a variant of `{}`, found {}",
        display_name(&e.name),
        shown(tree)
      ));
    }
  };
  let Some(index) = e.variants.iter().position(|v| names(written, &v.name))
  else {
    return Err(format!(
      "`{written}` isn't a variant of `{}`",
      display_name(&e.name)
    ));
  };
  let variant = &e.variants[index];
  let inner = variant.inner_type.unwrap_known();
  let payload = match (&inner, args) {
    _ if e.is_unit_variant(index) && args.is_empty() => Value::Unit,
    _ if e.is_unit_variant(index) => {
      return Err(format!(
        "`{written}` holds no value, but the text gives {}",
        args.len()
      ));
    }
    // A variant holding several values writes them one after another, not
    // as the struct holding them.
    (Type::Struct(s), args) if variant.several_values => {
      if args.len() != s.fields.len() {
        return Err(format!(
          "`{written}` holds {} values, but the text gives {}",
          s.fields.len(),
          args.len()
        ));
      }
      let mut fields = HashMap::new();
      for (field, arg) in s.fields.iter().zip(args) {
        fields.insert(
          field.name.clone(),
          read(arg, &field.field_type.unwrap_known())?,
        );
      }
      Value::Struct(fields)
    }
    (inner, [arg]) => read(arg, inner)?,
    (_, args) => {
      return Err(format!(
        "`{written}` holds one value, but the text gives {}",
        args.len()
      ));
    }
  };
  Ok(Value::Enum(variant.name.clone(), Box::new(payload)))
}
