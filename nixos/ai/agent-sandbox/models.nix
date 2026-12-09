{
  "openai-gpt-6.2-sol" = {
    provider = "codex";
    upstream_model = "gpt-6.2-sol";
    limit = { context = 1050000; input = 922000; output = 128000; };
    capabilities = {
      tools = true;
      input = [ "text" "image" ];
      output = [ "text" ];
    };
  };

  "abliterated-model-large-flash" = {
    provider = "abliteration";
    upstream_model = "abliterated-model-large-flash";
    limit = { context = 1048576; input = 1048576; output = 262144; };
    capabilities = {
      tools = true;
      input = [ "text" "image" ];
      output = [ "text" ];
    };
  };

  "abliterated-model" = {
    provider = "abliteration";
    upstream_model = "abliterated-model";
    limit = { context = 262144; input = 262144; output = 262134; };
    capabilities = {
      tools = true;
      input = [ "text" "image" ];
      output = [ "text" ];
    };
  };

  "abliterated-model-large-v2" = {
    provider = "abliteration";
    upstream_model = "abliterated-model-large-v2";
    limit = { context = 1000000; input = 1000000; output = 999990; };
    capabilities = {
      tools = true;
      input = [ "text" ];
      output = [ "text" ];
    };
  };

  "abliterated-model-large" = {
    provider = "abliteration";
    upstream_model = "abliterated-model-large";
    limit = { context = 1000000; input = 1000000; output = 999990; };
    capabilities = {
      tools = true;
      input = [ "text" ];
      output = [ "text" ];
    };
  };
}
