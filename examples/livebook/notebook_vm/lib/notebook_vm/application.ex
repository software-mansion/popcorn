defmodule NotebookVM.Application do
  @moduledoc false
  use Application

  # Livebook loads its runtime's code into the VM once it connects, as into
  # the standalone runtime's OS process. See LivebookWasm.Runtime.
  @impl true
  def start(_type, _args) do
    # The VM boots as a node, which Livebook's VM connects to once it's
    # registered
    PopcornExtensions.Distribution.register()
    NotebookVM.MixInstall.setup()
    children = [{Task, &NotebookVM.Docs.load/0}]
    Supervisor.start_link(children, strategy: :one_for_one, name: NotebookVM.Supervisor)
  end
end
