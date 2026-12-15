type migration_info = Review_model.migration_info = {
  plan : Ears.Migration_plan.t;
  findings : Ears.Finding.finding list;
  checked : Migrate.result option;
}

type t = Review_model.t

let build = Review_model.build
let to_markdown = Review_markdown.to_markdown
let path_text = Review_markdown.path_text
let version = Review_json.version
let to_json = Review_json.to_json
