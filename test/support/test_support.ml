let rec wait_for pid =
  try Unix.waitpid [] pid with
  | Unix.Unix_error (Unix.EINTR, _, _) -> wait_for pid

let run_isolated f =
  flush_all ();
  match Unix.fork () with
  | 0 ->
    (try
       Unix.putenv "OCAML_AGENT_CONFIG" "";
       List.iter
         (fun name -> Unix.putenv name "")
         [ "OCAML_AGENT_SYSTEM_PROMPT_FILE";
           "OCAML_AGENT_APPEND_SYSTEM_PROMPT_FILE"; "OCAML_AGENT_CONTEXT_DIR" ];
       f ();
       exit 0
     with exn ->
       Printf.eprintf "isolated test failed: %s\n" (Printexc.to_string exn);
       exit 1)
  | pid ->
    let _, status = wait_for pid in
    match status with
    | Unix.WEXITED 0 -> ()
    | Unix.WEXITED code ->
      failwith (Printf.sprintf "isolated test exited with status %d" code)
    | Unix.WSIGNALED signal ->
      failwith (Printf.sprintf "isolated test terminated by signal %d" signal)
    | Unix.WSTOPPED signal ->
      failwith (Printf.sprintf "isolated test stopped by signal %d" signal)

let run_tests tests = List.iter run_isolated tests

let find_on_path name =
  let path =
    match Sys.getenv_opt "PATH" with
    | Some value -> value
    | None -> "/usr/bin:/bin"
  in
  let rec search = function
    | [] -> failwith ("executable not found on PATH: " ^ name)
    | directory :: rest ->
      let candidate = Filename.concat directory name in
      (try
         Unix.access candidate [Unix.X_OK];
         candidate
       with Unix.Unix_error _ -> search rest)
  in
  search (String.split_on_char ':' path)

let write_text path text =
  let channel = open_out_bin path in
  Fun.protect
    ~finally:(fun () -> close_out channel)
    (fun () -> output_string channel text)

let rec find_project_root directory =
  if Sys.file_exists (Filename.concat directory "dune-project") then directory
  else
    let parent = Filename.dirname directory in
    if parent = directory then
      failwith ("could not find project root from: " ^ directory)
    else find_project_root parent

let project_root () =
  find_project_root (Filename.dirname (Unix.realpath Sys.executable_name))

let project_file relative_path =
  Filename.concat (project_root ()) relative_path

let configure_python directory =
  (* The fake reranker and the real DDG parser need only importable modules.
     Keep their third-party imports hermetic while using a discovered Python. *)
  let python =
    match Sys.getenv_opt "OCAML_AGENT_PYTHON" with
    | Some value when value <> "" -> value
    | _ -> find_on_path "python3"
  in
  let stubs = Filename.concat directory "python-stubs" in
  Unix.mkdir stubs 0o755;
  write_text (Filename.concat stubs "torch.py") "";
  write_text (Filename.concat stubs "transformers.py") "";
  write_text (Filename.concat stubs "bs4.py")
    {|from html.parser import HTMLParser

class _Node:
    def __init__(self, tag, attrs, parent, document):
        self.tag = tag
        self.attrs = dict(attrs)
        self.parent = parent
        self.document = document
        self.parts = []
        self.order = -1

    def get(self, name, default=None):
        return self.attrs.get(name, default)

    def get_text(self, separator=" ", strip=False):
        values = []
        def collect(node):
            for part in node.parts:
                if isinstance(part, str):
                    values.append(part)
                else:
                    collect(part)
        collect(self)
        text = separator.join(values)
        return " ".join(text.split()) if strip else text

    def find(self, tag, class_=None):
        for part in self.parts:
            if isinstance(part, _Node):
                classes = part.attrs.get("class", "").split()
                if part.tag == tag and (class_ is None or class_ in classes):
                    return part
                found = part.find(tag, class_)
                if found is not None:
                    return found
        return None

    def find_parent(self, tag):
        parent = self.parent
        while parent is not None:
            if parent.tag == tag:
                return parent
            parent = parent.parent
        return None

    def find_next(self, tag, class_=None):
        for node in self.document.nodes:
            if node.order <= self.order:
                continue
            classes = node.attrs.get("class", "").split()
            if node.tag == tag and (class_ is None or class_ in classes):
                return node
        return None

class _Document:
    def __init__(self):
        self.nodes = []
        self.root = _Node("[document]", [], None, self)

class _Parser(HTMLParser):
    def __init__(self, document):
        super().__init__()
        self.document = document
        self.current = document.root

    def add_node(self, tag, attrs):
        node = _Node(tag, attrs, self.current, self.document)
        node.order = len(self.document.nodes)
        self.document.nodes.append(node)
        self.current.parts.append(node)
        return node

    def handle_starttag(self, tag, attrs):
        node = self.add_node(tag, attrs)
        if tag not in {"area", "base", "br", "col", "embed", "hr", "img",
                       "input", "link", "meta", "param", "source", "track", "wbr"}:
            self.current = node

    def handle_startendtag(self, tag, attrs):
        self.add_node(tag, attrs)

    def handle_endtag(self, tag):
        node = self.current
        while node is not self.document.root:
            if node.tag == tag:
                self.current = node.parent
                return
            node = node.parent

    def handle_data(self, data):
        self.current.parts.append(data)

class BeautifulSoup:
    def __init__(self, text, parser):
        self.document = _Document()
        _Parser(self.document).feed(text)

    def select(self, query):
        tag, _, class_name = query.partition(".")
        return [
            node for node in self.document.nodes
            if node.tag == tag
            and class_name in node.attrs.get("class", "").split()
        ]
|};
  let pythonpath =
    match Sys.getenv_opt "PYTHONPATH" with
    | Some value when value <> "" -> stubs ^ ":" ^ value
    | _ -> stubs
  in
  Unix.putenv "PYTHONPATH" pythonpath;
  Unix.putenv "OCAML_AGENT_PYTHON" python;
  python
