defmodule EllieWeb.Graphql.Plugins.Sentry do
  @behaviour Absinthe.Phase
  @behaviour Absinthe.Plugin

  @impl Absinthe.Plugin
  def before_resolution(execution), do: execution

  @impl Absinthe.Plugin
  def after_resolution(execution), do: execution

  @impl Absinthe.Plugin
  def pipeline(pipeline, execution) do
    if Map.has_key?(execution.context, :original) do
      pipeline ++ [__MODULE__]
    else
      pipeline
    end
  end

  @impl Absinthe.Phase
  def run(blueprint, _opts) do
    case blueprint.execution.result do
      %{errors: [_ | _] = errors} ->
        Enum.each(errors, fn error ->
          Sentry.capture_message(error.message,
            extra: %{
              document: Map.get(blueprint.execution.context, :original),
              message: error.message,
              locations: error.locations,
              path: error.path,
              extra: error.extra
            }
          )
        end)

        {:ok, blueprint}

      _ ->
        {:ok, blueprint}
    end
  end
end
