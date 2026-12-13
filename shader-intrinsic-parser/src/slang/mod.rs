//! Slang intrinsics, parsed from the Slang core module reference.
//!
//! The reference at https://shader-slang.org/stdlib-reference/ is generated from markdown files
//! stored in https://github.com/shader-slang/stdlib-reference, which we download & parse:
//! - `global-decls/*.md`: global functions & constants.
//! - `types/<type>/index.md`: structs & enums, with one file per method in the same folder.
//! - `types/*.md`: type aliases (Texture2D...) & category pages.
//! - `interfaces/<interface>/index.md`: interfaces.

use std::{
    collections::HashMap,
    path::{Path, PathBuf},
};

use shader_sense::symbols::{
    symbol_list::ShaderSymbolList,
    symbols::{
        ShaderEnumValue, ShaderMember, ShaderMethod, ShaderParameter, ShaderSignature,
        ShaderSymbol, ShaderSymbolData, ShaderSymbolIntrinsic, ShaderSymbolMode,
    },
};

use crate::common::IntrinsicParser;

const ARCHIVE_URL: &str =
    "https://codeload.github.com/shader-slang/stdlib-reference/tar.gz/refs/heads/main";
const DOC_URL: &str = "https://shader-slang.org/stdlib-reference/";
/// Placeholder for `->` while parsing signatures.
const ARROW: &str = "\u{2192}";

pub struct SlangIntrinsicParser {}

impl IntrinsicParser for SlangIntrinsicParser {
    fn cache(&self, cache_path: &str) {
        std::fs::create_dir_all(cache_path).expect("Failed to create dir.");
        println!("Caching {} to {}", ARCHIVE_URL, cache_path);
        let response = ureq::get(ARCHIVE_URL)
            .call()
            .expect("Failed to download Slang reference.");
        let decoder = flate2::read::GzDecoder::new(response.into_reader());
        let mut archive = tar::Archive::new(decoder);
        for entry in archive.entries().expect("Failed to read archive.") {
            let mut entry = entry.expect("Failed to read archive entry.");
            let path = entry.path().expect("Invalid archive path.").into_owned();
            // Strip root folder (stdlib-reference-main/).
            let relative: PathBuf = path.components().skip(1).collect();
            if relative.as_os_str().is_empty() {
                continue;
            }
            let destination = Path::new(cache_path).join(relative);
            if let Some(parent) = destination.parent() {
                std::fs::create_dir_all(parent).expect("Failed to create dir.");
            }
            entry
                .unpack(&destination)
                .expect("Failed to unpack archive entry.");
        }
    }
    fn parse(&self, cache_path: &str) -> ShaderSymbolList {
        let root = Path::new(cache_path);
        let mut symbols = ShaderSymbolList::default();
        add_global_decls(&mut symbols, root);
        add_types(&mut symbols, root);
        add_keywords(&mut symbols);
        println!(
            "Found {} functions, {} types, {} constants, {} keywords.",
            symbols.functions.len(),
            symbols.types.len(),
            symbols.constants.len(),
            symbols.keywords.len()
        );
        symbols
    }
}

// ---------------------------------------------------------------------------
// Markdown page
// ---------------------------------------------------------------------------

/// A page of the reference, split in sections.
struct Page {
    title: String,
    sections: Vec<(String, String)>, // (heading, content)
    link: String,
    internal: bool,
}

impl Page {
    fn load(root: &Path, path: &Path) -> Option<Page> {
        let content = std::fs::read_to_string(path).ok()?;
        let mut title = None;
        let mut sections: Vec<(String, String)> = Vec::new();
        for line in content.lines() {
            if let Some(heading) = line.strip_prefix("## ") {
                sections.push((heading.trim().to_string(), String::new()));
            } else if let Some(heading) = line.strip_prefix("# ") {
                if title.is_none() {
                    title = Some(unescape_markdown(heading.trim()));
                }
            } else if let Some((_, section)) = sections.last_mut() {
                section.push_str(line);
                section.push('\n');
            }
        }
        let relative = path.strip_prefix(root).ok()?;
        let link = format!(
            "{}{}",
            DOC_URL,
            relative
                .to_string_lossy()
                .replace('\\', "/")
                .trim_end_matches(".md")
        ) + ".html";
        Some(Page {
            title: title?,
            sections,
            link,
            internal: content.contains("#### Internal Feature"),
        })
    }
    fn section(&self, heading: &str) -> Option<&str> {
        self.sections
            .iter()
            .find(|(h, _)| h == heading)
            .map(|(_, content)| content.as_str())
    }
    /// Description, with return value appended if any.
    fn description(&self) -> String {
        let mut description = self
            .section("Description")
            .map(html_to_markdown)
            .unwrap_or_default();
        if let Some(return_value) = self.section("Return value").map(html_to_markdown) {
            if !return_value.is_empty() {
                description = format!("{}\n\n**Returns:** {}", description, return_value)
                    .trim()
                    .to_string();
            }
        }
        description
    }
    /// Code of the signature block, as plain text.
    fn signature_code(&self) -> Option<String> {
        let regex = regex::Regex::new(r"(?s)<pre>(.*?)</pre>").unwrap();
        let section = self
            .section("Signature")
            .or_else(|| self.section("Signature "))?;
        let code = regex.captures(section)?.get(1)?.as_str();
        // Function types (`(T, T)->T`) would break generic brackets matching, protect arrows.
        let code = strip_html(code).replace("->", ARROW);
        Some(
            code.lines()
                .filter(|line| !line.trim_start().starts_with("///"))
                .collect::<Vec<&str>>()
                .join("\n"),
        )
    }
    /// Entries of a section, starting with `####`: (header, body).
    fn entries(&self, heading: &str) -> Vec<(String, String)> {
        let mut entries: Vec<(String, String)> = Vec::new();
        for line in self.section(heading).unwrap_or_default().lines() {
            if let Some(header) = line.strip_prefix("####") {
                entries.push((html_to_markdown(header), String::new()));
            } else if let Some((_, body)) = entries.last_mut() {
                body.push_str(line);
                body.push('\n');
            }
        }
        entries
            .into_iter()
            .map(|(header, body)| (header, html_to_markdown(&body)))
            .collect()
    }
    /// Description of each parameter, by name.
    fn parameter_descriptions(&self) -> HashMap<String, String> {
        let mut descriptions = HashMap::new();
        for (header, body) in self.entries("Parameters") {
            let name = header.split(':').next().unwrap_or("").trim().to_string();
            if !body.is_empty() {
                descriptions.entry(name).or_insert(body);
            }
        }
        descriptions
    }
    /// Links listed in a section with `* [label](target)`.
    fn listed_links(&self, heading: &str) -> Vec<(String, String)> {
        let regex = regex::Regex::new(r"^\*\s*\[([^\]]*)\]\(([^)]*)\)").unwrap();
        self.section(heading)
            .unwrap_or_default()
            .lines()
            .filter_map(|line| {
                let capture = regex.captures(line.trim())?;
                Some((
                    unescape_markdown(capture.get(1)?.as_str()),
                    capture.get(2)?.as_str().to_string(),
                ))
            })
            .collect()
    }
    /// Kind & name from title such as `struct vector<T, int N>`.
    fn kind_and_name(&self) -> (String, String) {
        match self.title.split_once(' ') {
            Some((kind, rest)) => (kind.to_string(), base_name(rest)),
            None => ("".into(), base_name(&self.title)),
        }
    }
    fn intrinsic(&self) -> ShaderSymbolMode {
        ShaderSymbolMode::Intrinsic(ShaderSymbolIntrinsic::new(
            self.description(),
            Some(self.link.clone()),
        ))
    }
}

// ---------------------------------------------------------------------------
// Text helpers
// ---------------------------------------------------------------------------

fn unescape_markdown(text: &str) -> String {
    let regex = regex::Regex::new(r"\\([\\`*_{}\[\]()#+\-.!<>|])").unwrap();
    regex.replace_all(text, "$1").into_owned()
}

fn unescape_html(text: &str) -> String {
    text.replace("&lt;", "<")
        .replace("&gt;", ">")
        .replace("&quot;", "\"")
        .replace("&#39;", "'")
        .replace("&nbsp;", " ")
        .replace("&amp;", "&")
}

/// Remove every html tag.
fn strip_html(text: &str) -> String {
    let regex = regex::Regex::new(r"<[^>]*>").unwrap();
    unescape_html(&regex.replace_all(text, ""))
}

/// Convert html of the description to markdown: code spans become inline code, links are removed.
fn html_to_markdown(text: &str) -> String {
    let tag_regex = regex::Regex::new(r"<(/?)([a-zA-Z]+)([^>]*)>").unwrap();
    let mut result = String::new();
    let mut stack: Vec<bool> = Vec::new(); // true if span is a code span.
    let mut last = 0;
    for capture in tag_regex.captures_iter(text) {
        let tag = capture.get(0).unwrap();
        result.push_str(&text[last..tag.start()]);
        last = tag.end();
        let closing = !capture[1].is_empty();
        let name = capture[2].to_lowercase();
        let attributes = &capture[3];
        match (name.as_str(), closing) {
            ("span", false) => {
                let is_code = attributes.contains("'code'") || attributes.contains("\"code\"");
                if is_code {
                    result.push('`');
                }
                stack.push(is_code);
            }
            ("span", true) => {
                if stack.pop() == Some(true) {
                    result.push('`');
                }
            }
            ("br", _) => result.push('\n'),
            _ => {}
        }
    }
    result.push_str(&text[last..]);
    let link_regex = regex::Regex::new(r"\[([^\]]*)\]\([^)]*\)").unwrap();
    let result = link_regex.replace_all(&result, "$1");
    let result = unescape_html(&unescape_markdown(&result));
    // Keep paragraphs, but join lines of a paragraph.
    result
        .split("\n\n")
        .map(|paragraph| {
            paragraph
                .lines()
                .map(|line| line.trim())
                .filter(|line| !line.is_empty())
                .collect::<Vec<&str>>()
                .join(" ")
        })
        .filter(|paragraph| !paragraph.is_empty())
        .collect::<Vec<String>>()
        .join("\n\n")
}

/// Name without generic parameters & conformance (`vector<T, int N> : IFoo` => `vector`).
fn base_name(text: &str) -> String {
    let name = text
        .split(|c: char| c == '<' || c == ' ')
        .next()
        .unwrap_or("")
        .trim();
    // Namespaced (`linalg::CoopMat`), keep the type name. Remove conformance (`T : IFoo`).
    let name = name.rsplit("::").next().unwrap_or(name);
    name.split(':').next().unwrap_or(name).trim().to_string()
}

/// Split at top level separator, ignoring the ones in templates or parenthesis.
fn split_top_level(text: &str, separator: char) -> Vec<String> {
    let mut parts = Vec::new();
    let mut depth = 0i32;
    let mut start = 0;
    for (index, c) in text.char_indices() {
        match c {
            '<' | '(' | '[' | '{' => depth += 1,
            '>' | ')' | ']' | '}' => depth -= 1,
            c if c == separator && depth == 0 => {
                parts.push(text[start..index].to_string());
                start = index + c.len_utf8();
            }
            _ => {}
        }
    }
    parts.push(text[start..].to_string());
    parts
        .into_iter()
        .map(|part| part.split_whitespace().collect::<Vec<&str>>().join(" "))
        .filter(|part| !part.is_empty())
        .collect()
}

/// Find the index of the first character at top level matching the predicate.
fn find_top_level(text: &str, predicate: impl Fn(&str) -> bool) -> Option<usize> {
    let mut depth = 0i32;
    for (index, c) in text.char_indices() {
        if depth == 0 && predicate(&text[index..]) {
            return Some(index);
        }
        match c {
            '<' | '(' | '[' => depth += 1,
            '>' | ')' | ']' => depth -= 1,
            _ => {}
        }
    }
    None
}

/// Remove a balanced `<...>` at the end of text.
fn strip_trailing_generics(text: &str) -> &str {
    let text = text.trim_end();
    if !text.ends_with('>') {
        return text;
    }
    let mut depth = 0;
    for (index, c) in text.char_indices().rev() {
        match c {
            '>' => depth += 1,
            '<' => {
                depth -= 1;
                if depth == 0 {
                    return text[..index].trim_end();
                }
            }
            _ => {}
        }
    }
    text
}

// ---------------------------------------------------------------------------
// Signatures
// ---------------------------------------------------------------------------

const PARAMETER_MODIFIERS: [&str; 5] = ["in", "out", "inout", "ref", "constref"];

fn parse_parameter(parameter: &str, descriptions: &HashMap<String, String>) -> ShaderParameter {
    // Remove default value.
    let parameter = match find_top_level(parameter, |rest| rest.starts_with('=')) {
        Some(index) => parameter[..index].trim(),
        None => parameter.trim(),
    };
    let mut tokens: Vec<&str> = parameter.split(' ').collect();
    let modifier = match tokens.first() {
        Some(first) if PARAMETER_MODIFIERS.contains(first) => Some(tokens.remove(0).to_string()),
        _ => None,
    };
    let joined = tokens.join(" ");
    // Name is the last token at top level, type might have spaces in generics.
    let mut depth = 0i32;
    let mut split = None;
    for (index, c) in joined.char_indices() {
        match c {
            '<' | '(' | '[' => depth += 1,
            '>' | ')' | ']' => depth -= 1,
            ' ' if depth == 0 => split = Some(index),
            _ => {}
        }
    }
    let (ty, label) = match split {
        Some(index) => (
            joined[..index].trim().to_string(),
            joined[index..].trim().to_string(),
        ),
        None => (joined.clone(), "".into()), // Unnamed parameter.
    };
    ShaderParameter {
        description: descriptions.get(&label).cloned().unwrap_or_default(),
        ty: ty.replace(ARROW, "->"),
        label,
        count: None,
        range: None,
        modifier,
    }
}

/// Equality constraints of a declaration (`where access == 0`), as (generic parameter, value).
type Constraints = Vec<(String, String)>;

/// A signature with the constraints on the generic parameters of its owner type.
#[derive(Clone)]
struct ConstrainedSignature {
    signature: ShaderSignature,
    constraints: Constraints,
}

/// Parse a function declaration such as
/// `vector<T, N> abs<T, int N>(vector<T, N> x) where T : __BuiltinIntegerType`.
/// Methods are prefixed by their owner: `T RWStructuredBuffer<T, L>.Load<TIndex>(TIndex location)`.
fn parse_function(
    declaration: &str,
    label: &str,
    description: &str,
    descriptions: &HashMap<String, String>,
) -> Option<ConstrainedSignature> {
    let declaration = declaration.split_whitespace().collect::<Vec<&str>>().join(" ");
    // Split where clauses.
    let (declaration, where_clauses) =
        match find_top_level(&declaration, |rest| rest.starts_with(" where ")) {
            Some(index) => (&declaration[..index], &declaration[index..]),
            None => (&declaration[..], ""),
        };
    let constraints = regex::Regex::new(r"where ([A-Za-z_][A-Za-z0-9_]*) == ([A-Za-z0-9_.]+)")
        .unwrap()
        .captures_iter(where_clauses)
        .map(|capture| (capture[1].to_string(), capture[2].to_string()))
        .collect();
    let open = find_top_level(declaration, |rest| rest.starts_with('('))?;
    let close = open + declaration[open..].rfind(')')?;
    let head = strip_trailing_generics(&declaration[..open]);
    let head = head.strip_suffix(label)?.trim_end();
    let return_type = match head.strip_suffix('.') {
        // Remove owner type.
        Some(owner) => {
            let owner = strip_trailing_generics(owner);
            // Owner might be namespaced (linalg::CoopMat).
            owner
                .trim_end_matches(|c: char| c.is_alphanumeric() || c == '_' || c == ':')
                .trim()
        }
        None => head,
    };
    // Remove attributes such as [ForceInline] & storage keywords.
    let return_type = regex::Regex::new(r"\[[^\]]*\]")
        .unwrap()
        .replace_all(return_type, "");
    let return_type = return_type
        .split(' ')
        .filter(|token| !matches!(*token, "static" | "override" | "" | "__generic"))
        .collect::<Vec<&str>>()
        .join(" ");
    let parameters = split_top_level(&declaration[open + 1..close], ',')
        .iter()
        .map(|parameter| parse_parameter(parameter, descriptions))
        .collect();
    Some(ConstrainedSignature {
        signature: ShaderSignature {
            returnType: if return_type.is_empty() {
                "void".into()
            } else {
                return_type.replace(ARROW, "->")
            },
            description: description.into(),
            parameters,
        },
        constraints,
    })
}

/// Key to find duplicated overloads.
fn signature_key(signature: &ShaderSignature) -> (String, Vec<(String, Option<String>)>) {
    (
        signature.returnType.clone(),
        signature
            .parameters
            .iter()
            .map(|p| (p.ty.clone(), p.modifier.clone()))
            .collect(),
    )
}

/// Remove overloads that look the same once constraints are removed.
fn dedup_signatures(signatures: Vec<ShaderSignature>) -> Vec<ShaderSignature> {
    let mut result: Vec<ShaderSignature> = Vec::new();
    for signature in signatures {
        if !result
            .iter()
            .any(|s| signature_key(s) == signature_key(&signature))
        {
            result.push(signature);
        }
    }
    result
}

/// Parse every signature of a function page.
fn parse_function_page(page: &Page, label: &str) -> Vec<ConstrainedSignature> {
    let Some(code) = page.signature_code() else {
        return vec![];
    };
    let description = page.description();
    let parameter_descriptions = page.parameter_descriptions();
    split_top_level(&code, ';')
        .iter()
        .filter_map(|declaration| {
            parse_function(declaration, label, &description, &parameter_descriptions)
        })
        // Overloads taking internal types are implementation details.
        .filter(|s| {
            !s.signature
                .parameters
                .iter()
                .any(|parameter| parameter.ty.starts_with("__"))
        })
        .collect()
}

// ---------------------------------------------------------------------------
// Generic specialization (type aliases)
// ---------------------------------------------------------------------------

/// Names of generic parameters from a title such as `struct _Texture<T, Shape, int isArray>`.
fn generic_names(title: &str) -> Vec<String> {
    let Some(open) = title.find('<') else {
        return vec![];
    };
    let Some(close) = title.rfind('>') else {
        return vec![];
    };
    split_top_level(&title[open + 1..close], ',')
        .iter()
        .filter_map(|parameter| {
            let parameter = parameter.split('=').next()?.trim();
            parameter.rsplit(' ').next().map(|name| name.to_string())
        })
        .collect()
}

/// Generic arguments that are known values: integer literals or texture shapes.
fn is_concrete(argument: &str) -> bool {
    argument.parse::<i64>().is_ok() || argument.starts_with("__Shape")
}

/// Replace generic parameters with their concrete arguments and simplify the result,
/// so that `vector<float, isArray+Shape.dimensions>` becomes `vector<float, 2>` for Texture2D.
fn specialize_type(ty: &str, arguments: &HashMap<String, String>) -> String {
    let word_regex = regex::Regex::new(r"\b[A-Za-z_][A-Za-z0-9_]*\b").unwrap();
    let ty = word_regex.replace_all(ty, |capture: &regex::Captures| {
        let word = &capture[0];
        match arguments.get(word) {
            Some(argument) if is_concrete(argument) => argument.clone(),
            _ => word.to_string(),
        }
    });
    let mut ty = ty.into_owned();
    for (shape, dimensions, plane_dimensions) in [
        ("__Shape1D", 1, 1),
        ("__Shape2D", 2, 2),
        ("__Shape3D", 3, 3),
        ("__ShapeCube", 3, 2),
        ("__ShapeBuffer", 1, 1),
    ] {
        ty = ty
            .replace(&format!("{}.dimensions", shape), &dimensions.to_string())
            .replace(&format!("{}.planeDimensions", shape), &plane_dimensions.to_string());
    }
    let sum_regex = regex::Regex::new(r"\b(\d+)\s*\+\s*(\d+)\b").unwrap();
    while let Some(capture) = sum_regex.captures(&ty) {
        let sum = capture[1].parse::<i64>().unwrap() + capture[2].parse::<i64>().unwrap();
        ty = ty.replacen(&capture[0], &sum.to_string(), 1);
    }
    ty
}

/// Specialize signatures for given generic arguments, removing the ones whose constraints fail.
fn specialize_signatures(
    signatures: &[ConstrainedSignature],
    arguments: &HashMap<String, String>,
) -> Vec<ShaderSignature> {
    let specialized = signatures
        .iter()
        .filter(|s| {
            s.constraints.iter().all(|(name, value)| {
                match arguments.get(name) {
                    Some(argument) if is_concrete(argument) => argument == value,
                    _ => true, // Free parameter, might match.
                }
            })
        })
        .map(|s| {
            let mut signature = s.signature.clone();
            signature.returnType = specialize_type(&signature.returnType, arguments);
            for parameter in &mut signature.parameters {
                parameter.ty = specialize_type(&parameter.ty, arguments);
            }
            signature
        })
        .collect();
    dedup_signatures(specialized)
}

// ---------------------------------------------------------------------------
// Symbols
// ---------------------------------------------------------------------------

fn list_markdown(directory: &Path) -> Vec<PathBuf> {
    let mut files: Vec<PathBuf> = match std::fs::read_dir(directory) {
        Ok(entries) => entries
            .filter_map(|entry| entry.ok().map(|e| e.path()))
            .filter(|path| path.extension().map_or(false, |e| e == "md"))
            .collect(),
        Err(_) => vec![],
    };
    files.sort();
    files
}

fn list_index_pages(directory: &Path) -> Vec<PathBuf> {
    let mut files: Vec<PathBuf> = match std::fs::read_dir(directory) {
        Ok(entries) => entries
            .filter_map(|entry| entry.ok().map(|e| e.path().join("index.md")))
            .filter(|path| path.is_file())
            .collect(),
        Err(_) => vec![],
    };
    files.sort();
    files
}

fn is_public(label: &str) -> bool {
    !label.is_empty() && !label.starts_with('_')
}

fn add_global_decls(symbols: &mut ShaderSymbolList, root: &Path) {
    let constant_regex =
        regex::Regex::new(r"^static const (.+?) ([A-Za-z_][A-Za-z0-9_]*) = (.+)$").unwrap();
    // Functions are merged by label, overloads might be on several pages.
    let mut functions: Vec<ShaderSymbol> = Vec::new();
    for path in list_markdown(&root.join("global-decls")) {
        let Some(page) = Page::load(root, &path) else {
            continue;
        };
        let label = base_name(&page.title);
        if page.internal || !is_public(&label) {
            continue;
        }
        let Some(code) = page.signature_code() else {
            continue; // Category page.
        };
        let code = code.split_whitespace().collect::<Vec<&str>>().join(" ");
        if let Some(capture) = constant_regex.captures(code.trim().trim_end_matches(';')) {
            symbols.constants.push(ShaderSymbol {
                label: capture[2].to_string(),
                requirement: None,
                data: ShaderSymbolData::Constants {
                    ty: capture[1].to_string(),
                    qualifier: "static const".into(),
                    value: capture[3].to_string(),
                },
                mode: page.intrinsic(),
            });
            continue;
        }
        let signatures = dedup_signatures(
            parse_function_page(&page, &label)
                .into_iter()
                .map(|s| s.signature)
                .collect(),
        );
        if signatures.is_empty() {
            continue;
        }
        match functions.iter_mut().find(|f| f.label == label) {
            Some(function) => {
                if let ShaderSymbolData::Functions { signatures: s } = &mut function.data {
                    s.extend(signatures);
                }
            }
            None => functions.push(ShaderSymbol {
                label,
                requirement: None,
                data: ShaderSymbolData::Functions { signatures },
                mode: page.intrinsic(),
            }),
        }
    }
    symbols.functions.extend(functions);
}

/// A struct or interface, with constraints of its methods kept for aliases specialization.
struct ParsedStruct {
    label: String,
    generics: Vec<String>,
    constructors: Vec<ConstrainedSignature>,
    members: Vec<ShaderMember>,
    methods: Vec<(String, ConstrainedSignature)>, // (label, signature)
    mode: ShaderSymbolMode,
    public: bool,
}

impl ParsedStruct {
    fn parse(root: &Path, path: &Path, page: &Page, label: &str) -> Self {
        let directory = path.parent().unwrap();
        let mut constructors = Vec::new();
        let mut methods = Vec::new();
        for (method_label, target) in page.listed_links("Methods") {
            let method_label = base_name(&method_label);
            if matches!(method_label.as_str(), "subscript" | "operator") {
                continue;
            }
            let method_path = directory.join(format!("{}.md", target.trim_end_matches(".html")));
            let Some(method_page) = Page::load(root, &method_path) else {
                continue;
            };
            if method_page.internal {
                continue;
            }
            let signatures = parse_function_page(&method_page, &method_label);
            if method_label == "init" {
                constructors.extend(signatures.into_iter().map(|mut s| {
                    s.signature.returnType = label.into();
                    s
                }));
            } else if is_public(&method_label) {
                methods.extend(signatures.into_iter().map(|s| (method_label.clone(), s)));
            }
        }
        let mut members = Vec::new();
        for heading in ["Fields", "Properties"] {
            for (header, body) in page.entries(heading) {
                // `elementCount : int = 2`
                let (name, ty) = match header.split_once(':') {
                    Some((name, ty)) => (
                        name.trim().to_string(),
                        ty.split('=').next().unwrap_or("").trim().to_string(),
                    ),
                    None => (header.trim().to_string(), "".into()),
                };
                if !is_public(&name) {
                    continue;
                }
                members.push(ShaderMember {
                    context: label.into(),
                    parameters: ShaderParameter {
                        ty,
                        label: name,
                        count: None,
                        description: body,
                        range: None,
                        modifier: None,
                    },
                });
            }
        }
        Self {
            label: label.into(),
            generics: generic_names(&page.title),
            constructors,
            members,
            methods,
            mode: page.intrinsic(),
            public: !page.internal && is_public(label),
        }
    }
    /// Build the struct for a label & generic arguments (no arguments means not specialized).
    fn specialize(&self, label: &str, arguments: &HashMap<String, String>) -> ShaderSymbolData {
        let constructors = specialize_signatures(&self.constructors, arguments)
            .into_iter()
            .map(|mut c| {
                c.returnType = label.into();
                c
            })
            .collect();
        let members = self
            .members
            .iter()
            .cloned()
            .map(|mut m| {
                m.context = label.into();
                m
            })
            .collect();
        // Specialize methods by label to keep their order.
        let mut methods = Vec::new();
        let mut labels: Vec<&String> = Vec::new();
        for (method_label, _) in &self.methods {
            if !labels.contains(&method_label) {
                labels.push(method_label);
            }
        }
        for method_label in labels {
            let signatures: Vec<ConstrainedSignature> = self
                .methods
                .iter()
                .filter(|(l, _)| l == method_label)
                .map(|(_, s)| s.clone())
                .collect();
            methods.extend(
                specialize_signatures(&signatures, arguments)
                    .into_iter()
                    .map(|signature| ShaderMethod {
                        context: label.into(),
                        label: method_label.clone(),
                        signature,
                        range: None,
                    }),
            );
        }
        ShaderSymbolData::Struct {
            constructors,
            members,
            methods,
        }
    }
}

fn parse_enum(page: &Page) -> ShaderSymbolData {
    ShaderSymbolData::Enum {
        values: page
            .entries("Values")
            .into_iter()
            .map(|(header, body)| {
                // `_Relaxed = 0_`
                let header = header.trim().trim_matches('_').trim();
                let (label, value) = match header.split_once('=') {
                    Some((label, value)) => (label.trim(), Some(value.trim().to_string())),
                    None => (header, None),
                };
                ShaderEnumValue {
                    label: label.into(),
                    description: body,
                    value,
                    range: None,
                }
            })
            .collect(),
    }
}

fn add_types(symbols: &mut ShaderSymbolList, root: &Path) {
    let mut types: Vec<ShaderSymbol> = Vec::new();
    // Internal structs are not exposed, but aliases might target them (Texture2D => _Texture).
    let mut structs: Vec<ParsedStruct> = Vec::new();
    // Structs, enums & interfaces.
    let pages = list_index_pages(&root.join("types"))
        .into_iter()
        .chain(list_index_pages(&root.join("interfaces")));
    for path in pages {
        let Some(page) = Page::load(root, &path) else {
            continue;
        };
        let (kind, label) = page.kind_and_name();
        if label.is_empty() {
            continue;
        }
        match kind.as_str() {
            "struct" | "interface" => {
                let parsed = ParsedStruct::parse(root, &path, &page, &label);
                if parsed.public {
                    types.push(ShaderSymbol {
                        label: label.clone(),
                        requirement: None,
                        data: parsed.specialize(&label, &HashMap::new()),
                        mode: parsed.mode.clone(),
                    });
                }
                structs.push(parsed);
            }
            "enum" => {
                if !page.internal && is_public(&label) {
                    types.push(ShaderSymbol {
                        label,
                        requirement: None,
                        data: parse_enum(&page),
                        mode: page.intrinsic(),
                    });
                }
            }
            _ => continue, // Extensions are mostly autodiff internals.
        }
    }
    // Type aliases, which reuse their target methods specialized (Texture2D => _Texture).
    for path in list_markdown(&root.join("types")) {
        let Some(page) = Page::load(root, &path) else {
            continue;
        };
        let (kind, label) = page.kind_and_name();
        if kind != "typealias" || page.internal || !is_public(&label) {
            continue;
        }
        // `typealias Texture2D<T, int sampleCount> = _Texture<T, __Shape2D, 0, 0, sampleCount>;`
        let target = page
            .signature_code()
            .and_then(|code| {
                code.split_once('=')
                    .map(|(_, t)| t.trim().trim_end_matches(';').trim().to_string())
            })
            .unwrap_or_default();
        let target_name = base_name(&target);
        let data = match structs.iter().find(|s| s.label == target_name) {
            Some(target_struct) => {
                let target_arguments: Vec<String> = match (target.find('<'), target.rfind('>')) {
                    (Some(open), Some(close)) => split_top_level(&target[open + 1..close], ','),
                    _ => vec![],
                };
                let arguments: HashMap<String, String> = target_struct
                    .generics
                    .iter()
                    .cloned()
                    .zip(target_arguments)
                    .collect();
                target_struct.specialize(&label, &arguments)
            }
            None => ShaderSymbolData::Types {
                constructors: vec![],
            },
        };
        types.push(ShaderSymbol {
            label,
            requirement: None,
            data,
            mode: page.intrinsic(),
        });
    }
    symbols.types.extend(types);
}

fn add_keywords(symbols: &mut ShaderSymbolList) {
    let link = Some("https://shader-slang.org/slang/user-guide/".to_string());
    let keywords = [
        ("import", "Import a module."),
        ("module", "Declare the module a file belongs to."),
        ("implementing", "Declare the module a file is implementing."),
        ("__include", "Include a file of the same module."),
        ("export", "Export a declaration from a module."),
        ("public", "Declaration is visible outside of its module."),
        ("internal", "Declaration is visible only in its module."),
        ("private", "Declaration is visible only in its type."),
        ("struct", "Declare a structure."),
        ("class", "Declare a class."),
        ("enum", "Declare an enumeration."),
        ("interface", "Declare an interface."),
        ("extension", "Extend an existing type with new members or conformances."),
        ("associatedtype", "Declare a type requirement in an interface."),
        ("typealias", "Declare an alias of a type."),
        ("typedef", "Declare an alias of a type."),
        ("namespace", "Declare a namespace."),
        ("let", "Declare an immutable variable, with its type inferred."),
        ("var", "Declare a mutable variable, with its type inferred."),
        ("func", "Declare a function with modern syntax."),
        ("property", "Declare a property with get and set accessors."),
        ("get", "Getter of a property."),
        ("set", "Setter of a property."),
        ("__init", "Declare a constructor."),
        ("__subscript", "Declare a subscript operator."),
        ("where", "Add constraints on generic parameters."),
        ("some", "Opaque type conforming to an interface."),
        ("dyn", "Dynamic type conforming to an interface."),
        ("This", "Type implementing an interface."),
        ("this", "Current instance."),
        ("override", "Override a default implementation of an interface."),
        ("static", "Static declaration."),
        ("const", "Constant declaration."),
        ("uniform", "Uniform shader parameter."),
        ("in", "Input parameter."),
        ("out", "Output parameter."),
        ("inout", "Input and output parameter."),
        ("ref", "Parameter passed by reference."),
        ("constref", "Parameter passed by constant reference."),
        ("return", "Return from a function."),
        ("if", "Conditional statement."),
        ("else", "Alternative of a conditional statement."),
        ("for", "Loop statement."),
        ("while", "Loop statement."),
        ("do", "Loop statement."),
        ("switch", "Switch statement."),
        ("case", "Case of a switch statement."),
        ("default", "Default case of a switch statement."),
        ("break", "Exit a loop or a switch."),
        ("continue", "Go to the next iteration of a loop."),
        ("discard", "Discard the current fragment."),
        ("defer", "Run a statement at the end of the current scope."),
        ("try", "Call a function that may throw."),
        ("throws", "Declare a function that may throw an error."),
        ("true", "Boolean true."),
        ("false", "Boolean false."),
        ("none", "Empty value of an Optional."),
        ("no_diff", "Exclude a parameter from differentiation."),
        ("fwd_diff", "Forward derivative of a differentiable function."),
        ("bwd_diff", "Backward derivative of a differentiable function."),
    ];
    symbols
        .keywords
        .extend(keywords.iter().map(|(label, description)| ShaderSymbol {
            label: label.to_string(),
            requirement: None,
            data: ShaderSymbolData::Keyword {},
            mode: ShaderSymbolMode::Intrinsic(ShaderSymbolIntrinsic::new(
                description.to_string(),
                link.clone(),
            )),
        }));
}

#[cfg(test)]
mod tests {
    use super::*;

    fn signature(declaration: &str, label: &str) -> ShaderSignature {
        parse_function(declaration, label, "", &HashMap::new())
            .unwrap_or_else(|| panic!("Failed to parse {}", declaration))
            .signature
    }

    fn parameters(signature: &ShaderSignature) -> Vec<(&str, &str, Option<&str>)> {
        signature
            .parameters
            .iter()
            .map(|p| (p.ty.as_str(), p.label.as_str(), p.modifier.as_deref()))
            .collect()
    }

    #[test]
    fn parse_generic_function() {
        let s = signature(
            "vector<T, N> abs<T, int N>(vector<T, N> x)\n    where T : __BuiltinIntegerType",
            "abs",
        );
        assert_eq!(s.returnType, "vector<T, N>");
        assert_eq!(parameters(&s), vec![("vector<T, N>", "x", None)]);
    }

    #[test]
    fn parse_method() {
        let s = signature(
            "T RWStructuredBuffer<T, L>.Load<TIndex>(\n    TIndex location,\n    out uint status)\n    where TIndex : __BuiltinIntegerType",
            "Load",
        );
        assert_eq!(s.returnType, "T");
        assert_eq!(
            parameters(&s),
            vec![("TIndex", "location", None), ("uint", "status", Some("out"))]
        );
    }

    #[test]
    fn parse_no_parameter_and_default() {
        let s = signature("void AllMemoryBarrier()", "AllMemoryBarrier");
        assert_eq!(s.returnType, "void");
        assert!(s.parameters.is_empty());
        let s = signature("float f(float a, int b = 0)", "f");
        assert_eq!(parameters(&s), vec![("float", "a", None), ("int", "b", None)]);
    }

    #[test]
    fn parse_function_type_parameter() {
        let code = "CoopMat<T, S, M, N> linalg::CoopMat<T, int M>.ReduceRow<TFunc>((T, T)->T combineOp)"
            .replace("->", ARROW);
        let s = signature(&code, "ReduceRow");
        assert_eq!(s.returnType, "CoopMat<T, S, M, N>");
        assert_eq!(parameters(&s), vec![("(T, T)->T", "combineOp", None)]);
        assert_eq!(base_name("linalg::CoopMat<T, int M>"), "CoopMat");
        assert_eq!(base_name("vector<T, int N> : IFoo"), "vector");
    }

    #[test]
    fn specialize_texture() {
        assert_eq!(
            generic_names("struct _Texture<T, Shape, int isArray, int isMS = 0>"),
            vec!["T", "Shape", "isArray", "isMS"]
        );
        let arguments: HashMap<String, String> = [
            ("T", "T"),
            ("Shape", "__Shape2D"),
            ("isArray", "1"),
            ("access", "0"),
        ]
        .iter()
        .map(|(a, b)| (a.to_string(), b.to_string()))
        .collect();
        assert_eq!(
            specialize_type("vector<float, isArray+Shape.dimensions>", &arguments),
            "vector<float, 3>"
        );
        assert_eq!(
            specialize_type("vector<int, Shape.planeDimensions>", &arguments),
            "vector<int, 2>"
        );
        let constrained = |access: &str| ConstrainedSignature {
            signature: signature("T _Texture<T, Shape>.Sample(vector<float, isArray+Shape.dimensions> location)", "Sample"),
            constraints: vec![("access".into(), access.into()), ("T".into(), "float".into())],
        };
        // access == 1 is filtered out, T is free so it might match.
        let signatures = specialize_signatures(&[constrained("0"), constrained("1")], &arguments);
        assert_eq!(signatures.len(), 1);
        assert_eq!(signatures[0].parameters[0].ty, "vector<float, 3>");
    }

    #[test]
    fn html_description() {
        assert_eq!(
            html_to_markdown(
                "An <span class='code'><a href=\"index.html#decl-N\" class=\"code_var\">N</a></span> component\nvector &lt;T&gt; [link](a.html)."
            ),
            "An `N` component vector <T> link."
        );
    }
}
