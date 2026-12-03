defmodule Elm.Platform.Exec do
  @moduledoc """
  Runs the Elm toolchain binaries as external processes.

  Erlang ports cannot close a child's stdin without closing the whole port,
  and cannot capture stdout and stderr separately. The command therefore runs
  through `sh`, which feeds stdin from a temporary file and writes stderr to
  another one.
  """

  defmodule Result do
    @moduledoc false
    defstruct [:status, out: "", err: ""]

    @type t :: %__MODULE__{status: non_neg_integer, out: String.t(), err: String.t()}
  end

  @script ~S(exec "$0" "$@" < "$ELLIE_EXEC_STDIN" 2> "$ELLIE_EXEC_STDERR")

  @doc """
  Runs `binary` with `args`.

  Options:

    * `:dir` - working directory
    * `:in` - data written to the process's stdin (default: empty)
    * `:single_cpu` - run under `sysconfcpus --num 1` when it is installed, so
      the Elm compiler does not size its runtime by the host's CPU count
  """
  @spec run(Path.t(), [String.t()], keyword) :: Result.t()
  def run(binary, args, opts \\ []) do
    {binary, args} = maybe_limit_cpus(binary, args, Keyword.get(opts, :single_cpu, false))

    # mktemp -d both creates the directory atomically and makes it 0700, so
    # concurrent runs cannot collide and other users cannot read the sources.
    {scratch, 0} =
      System.cmd("mktemp", ["-d", Path.join(System.tmp_dir!(), "ellie-exec-XXXXXX")])

    scratch = String.trim_trailing(scratch, "\n")
    File.chmod!(scratch, 0o700)
    stdin_path = Path.join(scratch, "stdin")
    stderr_path = Path.join(scratch, "stderr")

    try do
      File.write!(stdin_path, Keyword.get(opts, :in, ""))

      cmd_opts =
        [env: [{"ELLIE_EXEC_STDIN", stdin_path}, {"ELLIE_EXEC_STDERR", stderr_path}]] ++
          case Keyword.fetch(opts, :dir) do
            {:ok, dir} -> [cd: dir]
            :error -> []
          end

      {out, status} = System.cmd("sh", ["-c", @script, binary | args], cmd_opts)

      err =
        case File.read(stderr_path) do
          {:ok, err} -> err
          {:error, _} -> ""
        end

      %Result{status: status, out: out, err: err}
    after
      File.rm_rf(scratch)
    end
  end

  defp maybe_limit_cpus(binary, args, false), do: {binary, args}

  defp maybe_limit_cpus(binary, args, true) do
    case System.find_executable("sysconfcpus") do
      nil -> {binary, args}
      sysconfcpus -> {sysconfcpus, ["--num", "1", binary | args]}
    end
  end
end
