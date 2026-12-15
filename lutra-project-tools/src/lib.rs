pub mod docs;

use std::path;

use lutra_compiler::{Project, codespan, pr};

pub fn update_schema(
    project: &Project,
    schema: &str,
) -> Result<Option<path::PathBuf>, anyhow::Error> {
    let Some(def_path) = find_schema_module_def(project)? else {
        return Ok(None);
    };

    let edit = rewrite_module_contents(project, &def_path, schema)?;
    let (path_written, _new_content) = write_edit(&project.source, edit)?;
    Ok(Some(path_written.to_path_buf()))
}

/// Find the unique `@schema`-annotated module in the project.
fn find_schema_module_def(project: &Project) -> Result<Option<pr::Path>, anyhow::Error> {
    let annotated = project.find_by_anno(pr::Anno::as_std_schema);

    match annotated.len() {
        0 => Ok(None),
        1 => Ok(Some(annotated.into_iter().next().unwrap().0)),
        n => Err(anyhow::anyhow!(
            "found {n} modules annotated with @schema, expected at most one"
        )),
    }
}

fn rewrite_module_contents<'p, 'c>(
    project: &'p Project,
    def: &'p pr::Path,
    contents: &'c str,
) -> Result<codespan::TextEdit<'c>, anyhow::Error> {
    let module_def = project.root_module.get_module(def.as_steps()).unwrap();
    let span_content = module_def
        .span_content
        .ok_or_else(|| anyhow::anyhow!("@schema module has no content span"))?;

    // Externals pulled from the runner are identified relative to the
    // @schema module, regardless of where the module lives in the project.
    let annotations = match project.root_module.get(def) {
        Some(module) => &module.annotations,
        None => &module_def.annotations, // project root
    };
    let is_external_root = (annotations.iter())
        .filter(|a| a.as_std_external_root().is_some())
        .any(|a| !a.expr.span.is_some_and(|s| is_within(s, span_content)));
    if is_external_root {
        return Ok(codespan::TextEdit::new(span_content, contents));
    }
    let contents = format!("\n@!std::external_root\n{contents}");
    Ok(codespan::TextEdit::new(span_content, contents))
}

fn is_within(inner: codespan::Span, outer: codespan::Span) -> bool {
    inner.source_id == outer.source_id && outer.start <= inner.start && inner.end() <= outer.end()
}

fn write_edit<'s>(
    source_tree: &'s lutra_compiler::SourceTree,
    edit: codespan::TextEdit<'_>,
) -> Result<(&'s path::Path, String), anyhow::Error> {
    // find source
    let (rel_path, source) = (source_tree.get_by_id(edit.span.source_id))
        .ok_or_else(|| anyhow::anyhow!("source file not found"))?;

    // apply
    let new_content = codespan::apply_text_edits(source, &[edit]);

    // write to fs
    let abs_path = source_tree.get_absolute_path(rel_path);
    std::fs::write(&abs_path, &new_content)?;

    Ok((rel_path, new_content))
}

#[cfg(test)]
mod tests {
    use lutra_compiler::{SourceTree, codespan};

    /// Applies a pulled schema to the project, the same way [super::update_schema] does,
    /// but in memory.
    fn _pull(source_tree: SourceTree, schema: &str) -> SourceTree {
        let project = lutra_compiler::check(source_tree, Default::default()).unwrap();
        let def_path = super::find_schema_module_def(&project).unwrap().unwrap();
        let edit = super::rewrite_module_contents(&project, &def_path, schema).unwrap();

        let mut source_tree = project.source;
        let (path, source) = source_tree.get_by_id(edit.span.source_id).unwrap();
        let (path, new_content) = (
            path.to_path_buf(),
            codespan::apply_text_edits(source, &[edit]),
        );
        source_tree.replace(&path, new_content);
        source_tree
    }

    fn _pull_twice(source_tree: SourceTree, schema: &str) -> String {
        let source_tree = _pull(source_tree, schema);
        let first = source_tree
            .get_sources()
            .map(|(_, c)| c.clone())
            .collect::<Vec<_>>();

        let source_tree = _pull(source_tree, schema);
        let second = source_tree
            .get_sources()
            .map(|(_, c)| c.clone())
            .collect::<Vec<_>>();
        assert_eq!(first, second, "pull is not idempotent");

        // externals are identified relative to the @schema module
        let project = lutra_compiler::check(source_tree, Default::default()).unwrap();
        let (path, _) = project.find_by_anno(lutra_compiler::pr::Anno::as_std_schema)[0].clone();
        let fq = path.append(lutra_compiler::pr::Path::new(["linear", "count"].to_vec()));
        assert_eq!(project.root_module.get_external_id(&fq), "linear::count");

        second.join("\n---\n")
    }

    const SCHEMA: &str = "module linear {\n  external func count(): Int64\n}";

    #[test]
    fn pull_inline_module() {
        let source = "@std::schema\nmodule cap {}\n";
        let tree = SourceTree::single("".into(), source.into());
        assert_eq!(
            _pull_twice(tree, SCHEMA),
            "@std::schema\nmodule cap {\n@!std::external_root\nmodule linear {\n  external func count(): Int64\n}}\n"
        );
    }

    #[test]
    fn pull_inline_module_external_root() {
        let source = "@std::schema\n@std::external_root\nmodule cap {}\n";
        let tree = SourceTree::single("".into(), source.into());
        assert_eq!(
            _pull_twice(tree, SCHEMA),
            "@std::schema\n@std::external_root\nmodule cap {module linear {\n  external func count(): Int64\n}}\n"
        );
    }

    #[test]
    fn pull_file_module() {
        let tree = SourceTree::new(
            [
                ("module.lt".into(), "module foo {}\n".into()),
                ("cap.lt".into(), "submodule\n@!std::schema\n".into()),
            ],
            "".into(),
        );
        assert_eq!(
            _pull_twice(tree, SCHEMA),
            "module foo {}\n\n---\nsubmodule\n@!std::schema\n@!std::external_root\nmodule linear {\n  external func count(): Int64\n}\n"
        );
    }
}
