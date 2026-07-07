use nquads_syntax::NquadsParse;
use std::path::Path;

fn parse<P: AsRef<Path>>(path: P) {
	let _ = env_logger::builder().is_test(true).try_init();
	match std::fs::read_to_string(&path) {
		Ok(buffer) => {
			match nquads_syntax::GrdfNquadDocument::parse_str(&buffer) {
				Ok(_) => (), // success!
				Err(e) => {
					log::error!("parse error: {e}");
					panic!("parse error: {e:?}")
				}
			}
		}
		Err(e) => {
			log::error!("unable to read file `{}`: {}", path.as_ref().display(), e);
			panic!("IO error: {e:?}")
		}
	}
}

#[test]
fn pg01() {
	parse("tests/positive/grdf/01.nq")
}
