type output = Sandbox.output = {
  stdout : string;
  stderr : string;
  exit_code : int;
  truncated : bool;
}

let max_output_bytes = Sandbox.max_output_bytes
let execute = Sandbox.default_capability.execute
