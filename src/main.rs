use clap::Parser;
use std::collections::HashSet;
use std::fmt;
use std::fs;
use std::path::PathBuf;
use std::process;

#[derive(Parser)]
struct Cli {
    /// Path to the EditorConfig file to parse
    path: PathBuf,
}

#[derive(Debug, PartialEq, Eq)]
struct Property {
    key: String,
    value: String,
}

#[derive(Debug, PartialEq, Eq)]
struct Section {
    glob: String,
    properties: Vec<Property>,
}

#[derive(Debug, PartialEq, Eq)]
struct Config {
    root: Option<bool>,
    sections: Vec<Section>,
}

#[derive(Debug, PartialEq, Eq)]
struct ParseError {
    line: usize,
    message: String,
}

impl ParseError {
    fn new(line: usize, message: impl Into<String>) -> Self {
        Self {
            line,
            message: message.into(),
        }
    }
}

impl fmt::Display for ParseError {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "line {}: {}", self.line, self.message)
    }
}

fn parse(input: &[u8]) -> Result<Config, ParseError> {
    let text = std::str::from_utf8(input).map_err(|error| {
        ParseError::new(line_at_byte(input, error.valid_up_to()), "invalid UTF-8")
    })?;
    validate_line_structure(text)?;

    let mut config = Config {
        root: None,
        sections: Vec::new(),
    };
    let mut current = None;
    let mut keys = HashSet::new();

    for (index, raw_line) in text.split('\n').enumerate() {
        let line_number = index + 1;
        let raw_line = raw_line.strip_suffix('\r').unwrap_or(raw_line);
        let raw_line = if line_number == 1 {
            raw_line.strip_prefix('\u{feff}').unwrap_or(raw_line)
        } else {
            raw_line
        };
        let line = raw_line.trim();

        if line.is_empty() || line.starts_with('#') || line.starts_with(';') {
            continue;
        }

        if line.starts_with('[') {
            let glob = parse_header(line, line_number)?;
            config.sections.push(Section {
                glob,
                properties: Vec::new(),
            });
            current = Some(config.sections.len() - 1);
            keys.clear();
            continue;
        }

        let (key, value) = parse_assignment(line, line_number)?;
        let normalized_key = key.to_ascii_lowercase();

        if current.is_none() {
            if normalized_key != "root" {
                return Err(ParseError::new(
                    line_number,
                    "only a root declaration is allowed before the first section",
                ));
            }
            if config.root.is_some() {
                return Err(ParseError::new(line_number, "duplicate key 'root'"));
            }
            config.root = Some(parse_boolean(value, line_number, "root")?);
            continue;
        }

        if normalized_key == "root" {
            return Err(ParseError::new(
                line_number,
                "root declaration must appear before all sections",
            ));
        }
        if !keys.insert(normalized_key.clone()) {
            return Err(ParseError::new(
                line_number,
                format!("duplicate key '{key}'"),
            ));
        }
        validate_value(&normalized_key, value, line_number)?;
        config.sections[current.expect("current section exists")]
            .properties
            .push(Property {
                key: key.to_owned(),
                value: value.to_owned(),
            });
    }

    Ok(config)
}

fn line_at_byte(input: &[u8], byte: usize) -> usize {
    input[..byte]
        .iter()
        .filter(|&&value| value == b'\n')
        .count()
        + 1
}

fn validate_line_structure(text: &str) -> Result<(), ParseError> {
    let mut line = 1;
    let mut chars = text.chars().peekable();
    while let Some(character) = chars.next() {
        match character {
            '\n' => line += 1,
            '\r' if chars.peek() == Some(&'\n') => {}
            '\r' => return Err(ParseError::new(line, "bare carriage return")),
            '\t' => {}
            value if value.is_control() => {
                return Err(ParseError::new(line, "invalid control character"));
            }
            _ => {}
        }
    }
    Ok(())
}

fn parse_header(line: &str, line_number: usize) -> Result<String, ParseError> {
    if !line.ends_with(']') {
        return Err(ParseError::new(line_number, "malformed section header"));
    }
    let glob = &line[1..line.len() - 1];
    if glob.is_empty() || glob.trim() != glob {
        return Err(ParseError::new(
            line_number,
            "invalid empty or padded section glob",
        ));
    }
    validate_glob(glob).map_err(|message| ParseError::new(line_number, message))?;
    Ok(glob.to_owned())
}

fn validate_glob(glob: &str) -> Result<(), &'static str> {
    let chars: Vec<char> = glob.chars().collect();
    let mut index = 0;
    let mut brace_depth = 0;

    while index < chars.len() {
        match chars[index] {
            '\\' => {
                index += 1;
                if index == chars.len() {
                    return Err("section glob ends with an escape");
                }
            }
            '[' => {
                let start = index;
                index += 1;
                if index < chars.len() && matches!(chars[index], '!' | '^') {
                    index += 1;
                }
                let content_start = index;
                let mut escaped = false;
                while index < chars.len() {
                    if !escaped && chars[index] == ']' {
                        break;
                    }
                    escaped = !escaped && chars[index] == '\\';
                    if chars[index] != '\\' || escaped {
                        index += 1;
                    }
                }
                if index == chars.len() {
                    return Err("unclosed character class in section glob");
                }
                if index == content_start
                    || (index == content_start + 1 && chars[content_start] == '-')
                {
                    return Err("empty character class in section glob");
                }
                if chars[content_start..index].contains(&'[') || start + 1 == index {
                    return Err("malformed character class in section glob");
                }
            }
            '{' => {
                if brace_depth != 0 {
                    return Err("nested braces in section glob");
                }
                brace_depth = 1;
            }
            '}' => {
                if brace_depth == 0 {
                    return Err("unmatched closing brace in section glob");
                }
                brace_depth = 0;
            }
            ',' if brace_depth == 1 => {
                if index == 0 || matches!(chars[index - 1], '{' | ',') {
                    return Err("empty brace alternative in section glob");
                }
                if index + 1 == chars.len() || matches!(chars[index + 1], '}' | ',') {
                    return Err("empty brace alternative in section glob");
                }
            }
            ']' => return Err("unmatched closing bracket in section glob"),
            value if value.is_control() => return Err("control character in section glob"),
            _ => {}
        }
        index += 1;
    }

    if brace_depth != 0 {
        return Err("unclosed brace in section glob");
    }
    Ok(())
}

fn parse_assignment(line: &str, line_number: usize) -> Result<(&str, &str), ParseError> {
    let separator = line
        .char_indices()
        .find(|(_, character)| matches!(character, '=' | ':'))
        .map(|(index, _)| index)
        .ok_or_else(|| ParseError::new(line_number, "expected a key-value assignment"))?;
    let key = line[..separator].trim();
    let value = line[separator + 1..].trim();

    if key.is_empty()
        || !key.chars().all(|character| {
            character.is_ascii_alphanumeric() || matches!(character, '_' | '-' | '.')
        })
    {
        return Err(ParseError::new(line_number, "invalid property key"));
    }
    if value.is_empty() {
        return Err(ParseError::new(
            line_number,
            "property value cannot be empty",
        ));
    }
    Ok((key, value))
}

fn validate_value(key: &str, value: &str, line: usize) -> Result<(), ParseError> {
    let normalized = value.to_ascii_lowercase();
    if normalized == "unset" {
        return Ok(());
    }

    match key {
        "indent_style" => one_of(key, value, line, &["space", "tab"]),
        "indent_size" => {
            if normalized == "tab" || positive_integer(value) {
                Ok(())
            } else {
                Err(invalid_value(line, key, value))
            }
        }
        "tab_width" => {
            if positive_integer(value) {
                Ok(())
            } else {
                Err(invalid_value(line, key, value))
            }
        }
        "end_of_line" => one_of(key, value, line, &["lf", "crlf", "cr"]),
        "charset" => one_of(
            key,
            value,
            line,
            &["latin1", "utf-8", "utf-8-bom", "utf-16be", "utf-16le"],
        ),
        "trim_trailing_whitespace" | "insert_final_newline" => {
            parse_boolean(value, line, key).map(|_| ())
        }
        "max_line_length" => {
            if normalized == "off" || positive_integer(value) {
                Ok(())
            } else {
                Err(invalid_value(line, key, value))
            }
        }
        _ => Ok(()),
    }
}

fn positive_integer(value: &str) -> bool {
    !value.is_empty()
        && value.bytes().all(|byte| byte.is_ascii_digit())
        && value.parse::<u64>().is_ok_and(|number| number > 0)
}

fn one_of(key: &str, value: &str, line: usize, allowed: &[&str]) -> Result<(), ParseError> {
    if allowed
        .iter()
        .any(|candidate| value.eq_ignore_ascii_case(candidate))
    {
        Ok(())
    } else {
        Err(invalid_value(line, key, value))
    }
}

fn parse_boolean(value: &str, line: usize, key: &str) -> Result<bool, ParseError> {
    if value.eq_ignore_ascii_case("true") {
        Ok(true)
    } else if value.eq_ignore_ascii_case("false") {
        Ok(false)
    } else {
        Err(invalid_value(line, key, value))
    }
}

fn invalid_value(line: usize, key: &str, value: &str) -> ParseError {
    ParseError::new(line, format!("invalid value '{value}' for '{key}'"))
}

fn print_config(config: &Config) {
    match config.root {
        Some(root) => println!("root = {root}"),
        None => println!("root = unspecified"),
    }
    for section in &config.sections {
        println!("[{}]", section.glob);
        for property in &section.properties {
            println!("{} = {}", property.key, property.value);
        }
    }
}

fn run() -> Result<(), String> {
    let cli = Cli::parse();
    let input = fs::read(&cli.path)
        .map_err(|error| format!("could not read '{}': {error}", cli.path.display()))?;
    let config = parse(&input).map_err(|error| error.to_string())?;
    print_config(&config);
    Ok(())
}

fn main() {
    if let Err(error) = run() {
        eprintln!("error: {error}");
        process::exit(1);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn error(input: &str) -> String {
        parse(input.as_bytes()).unwrap_err().to_string()
    }

    #[test]
    fn parses_complete_configuration() {
        let config = parse(
            b"root = true\n\n[*]\ncharset = utf-8\nend_of_line = lf\ninsert_final_newline = true\n\n[*.rs]\nindent_style = space\nindent_size = 4\n",
        )
        .unwrap();

        assert_eq!(config.root, Some(true));
        assert_eq!(config.sections.len(), 2);
        assert_eq!(config.sections[1].glob, "*.rs");
        assert_eq!(config.sections[1].properties[1].value, "4");
    }

    #[test]
    fn accepts_comments_colons_custom_keys_and_unset() {
        let config = parse(
            b"# comment\n; comment\nroot:false\n[lib/**.{rs,toml}]\ncustom.key: value\nindent_size = unset\n",
        )
        .unwrap();

        assert_eq!(config.root, Some(false));
        assert_eq!(config.sections[0].properties.len(), 2);
    }

    #[test]
    fn rejects_duplicate_keys_case_insensitively() {
        assert_eq!(
            error("[*.rs]\nindent_style = space\nINDENT_STYLE = tab\n"),
            "line 3: duplicate key 'INDENT_STYLE'"
        );
    }

    #[test]
    fn rejects_invalid_standard_values() {
        assert!(error("[*]\ncharset = ascii\n").contains("invalid value 'ascii'"));
        assert!(error("[*]\nindent_size = 0\n").contains("invalid value '0'"));
        assert!(error("root = yes\n").contains("invalid value 'yes'"));
    }

    #[test]
    fn rejects_malformed_headers_and_globs() {
        assert!(error("[*.rs\n").contains("malformed section header"));
        assert!(error("[file[abc]\n").contains("unclosed character class"));
        assert!(error("[*.{rs,}]\n").contains("empty brace alternative"));
        assert!(error("[]\n").contains("empty or padded"));
    }

    #[test]
    fn rejects_invalid_line_structure_and_utf8() {
        assert!(error("[*]\rkey=value").contains("bare carriage return"));
        assert!(
            parse(&[b'[', 0xff, b']'])
                .unwrap_err()
                .to_string()
                .contains("invalid UTF-8")
        );
    }

    #[test]
    fn rejects_properties_outside_sections() {
        assert!(error("indent_style = space\n").contains("only a root declaration"));
        assert!(error("[*]\nroot = true\n").contains("must appear before"));
    }
}
