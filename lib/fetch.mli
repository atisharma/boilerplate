type detailed_output = {
  output : Tool.output;
  response_id : string option;
  text : string;
  url : string;
}

type detailed_result = {
  url : string;
  output : (detailed_output, string) result;
}

val execute_detailed : url:string -> (detailed_output, string) result
val execute : url:string -> (Tool.output, string) result
val execute_many : urls:string list -> (Tool.output, string) result
val execute_many_detailed : urls:string list -> detailed_result list
val details_for_results : detailed_result list -> Yojson.Basic.t
val combined_details_for_results : query:string -> detailed_result list -> Yojson.Basic.t
val combined_response_id : query:string -> detailed_result list -> string option
val details : detailed_output -> Yojson.Basic.t
