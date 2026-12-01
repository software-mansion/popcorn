defmodule NotebookVM.GitHubSCM do
  @moduledoc """
  Mix's SCM for Git dependencies in the VM, in place of `Mix.SCM.Git`, which
  runs `git`: the browser can't run OS processes. It downloads the files of a
  GitHub repository's commit or tag instead. Other hosts' repositories and
  submodules aren't supported.

  GitHub's endpoints that give a whole repository, Git's HTTP protocol and
  codeload.github.com's archives, don't let other origins fetch, so the files
  download one by one, from a list:

    * A commit's files are listed by jsDelivr, and download from
      raw.githubusercontent.com by the commit.

    * A tag's files are listed and served by jsDelivr, which doesn't give the
      tag's commit, so the lock has the tag.

    * Any other ref, like a branch, resolves to a commit and its files at
      ungh.cc, a caching proxy of GitHub's API, and the files download from
      raw.githubusercontent.com by the commit. When ungh.cc fails, GitHub's
      API resolves the ref instead, which allows 60 requests an hour for each
      IP address, and takes two. Either way, Mix's output warns, and suggests
      the commit to pin. So do commits and tags that jsDelivr doesn't list.

  The lock is otherwise `Mix.SCM.Git`'s, and the checkout's commit or tag is in
  a file of its own, rather than in `.git`.
  """
  @behaviour Mix.SCM

  @checkout_file ".github_checkout"
  @downloads 16
  @timeout 60_000

  @impl true
  def fetchable?, do: true

  # Those of Mix.SCM.Git that don't run git: the options are the same
  @impl true
  defdelegate format(opts), to: Mix.SCM.Git

  @impl true
  defdelegate format_lock(opts), to: Mix.SCM.Git

  @impl true
  defdelegate accepts_options(app, opts), to: Mix.SCM.Git

  @impl true
  defdelegate equal?(opts1, opts2), to: Mix.SCM.Git

  @impl true
  def managers(_opts), do: []

  @impl true
  def checked_out?(opts) do
    File.regular?(Path.join(opts[:checkout], @checkout_file))
  end

  @impl true
  def lock_status(opts) do
    lock = opts[:lock]

    cond do
      lock_rev = lock_rev(lock, opts) ->
        if checked_out(opts[:checkout]) == {opts[:git], lock_rev}, do: :ok, else: :mismatch

      is_nil(lock) ->
        :mismatch

      true ->
        :outdated
    end
  end

  @impl true
  def checkout(opts), do: download(opts)

  @impl true
  def update(opts), do: download(opts)

  defp download(opts) do
    Mix.shell().print_app()
    {owner, repo} = github_repo!(opts[:git])
    {:ok, _apps} = Application.ensure_all_started(:inets)

    if opts[:submodules] do
      Mix.raise("Git submodules aren't supported in the browser: #{opts[:git]}")
    end

    rev = lock_rev(opts[:lock], opts) || opts[:ref] || opts[:tag] || opts[:branch] || "HEAD"
    %{rev: locked, files: files, base: base} = resolve(owner, repo, rev, opts[:tag])
    files = sparse(files, opts[:sparse])

    path = opts[:checkout]
    File.rm_rf!(path)
    File.mkdir_p!(opts[:dest])
    Mix.shell().info("Downloading #{length(files)} files of #{owner}/#{repo} at #{short(locked)}")

    files
    |> Task.async_stream(&download_file(base, path, &1),
      max_concurrency: @downloads,
      timeout: :infinity,
      ordered: false
    )
    |> Enum.each(fn
      {:ok, :ok} ->
        :ok

      {:ok, {:error, file, reason}} ->
        Mix.raise("Downloading #{file} of #{owner}/#{repo} failed: #{reason}")
    end)

    File.write!(Path.join(path, @checkout_file), "#{opts[:git]}\n#{locked}\n")
    {:git, opts[:git], locked, lock_opts(opts)}
  end

  # HTTPS, SSH and scp-like URLs, as `github:` gives the first
  defp github_repo!(url) do
    case Regex.run(
           ~r{^(?:https?://|ssh://git@|git@)github\.com[:/]([^/]+)/(.+?)(?:\.git)?/?$},
           url
         ) do
      [_, owner, repo] -> {owner, repo}
      nil -> Mix.raise("Only GitHub's repositories can be installed in the browser, got: #{url}")
    end
  end

  # A Git sparse checkout of a directory
  defp sparse(files, nil), do: files

  defp sparse(files, dir) do
    dir = String.trim(dir, "/")

    Enum.filter(files, fn %{path: path} ->
      path == dir or String.starts_with?(path, dir <> "/")
    end)
  end

  ## Listing the files

  # The files, with their modes, the base URL to download them from, and the
  # rev to lock
  defp resolve(owner, repo, rev, tag) do
    with true <- commit?(rev) or rev == tag,
         {:ok, source} <- jsdelivr(owner, repo, rev) do
      source
    else
      false ->
        warn("""
        GitHub dependencies without specified tag or commit SHA are resolved with ungh.cc,
        with fallback to GitHub's API (rate limited per IP).
        To avoid relying on them, provide a tag or commit SHA.\
        """)

        result = resolve_commit(owner, repo, rev)

        warn("#{rev} of #{owner}/#{repo} was resolved to ref: \"#{result.rev}\"")

        result

      {:error, reason} ->
        warn("""
        jsDelivr didn't list #{rev} of #{owner}/#{repo} (#{reason}), trying ungh.cc\
        """)

        resolve_commit(owner, repo, rev)
    end
  end

  # A commit's files download from GitHub, and a tag's from jsDelivr, which
  # gives a tag as its version, like 1.1.1 for v1.1.1
  defp jsdelivr(owner, repo, rev) do
    url =
      "https://data.jsdelivr.com/v1/packages/gh/#{owner}/#{repo}@#{encode(rev)}?structure=flat"

    case get_json(url) do
      {:ok, %{"version" => version, "files" => files}}
      when version == rev or "v" <> version == rev ->
        base =
          if commit?(rev),
            do: raw(owner, repo, rev),
            else: "https://cdn.jsdelivr.net/gh/#{owner}/#{repo}@#{version}"

        files = for %{"name" => "/" <> path} <- files, do: %{path: path, mode: "100644"}
        {:ok, %{rev: rev, files: files, base: base}}

      {:ok, %{"version" => version}} ->
        {:error, "it gave #{inspect(version)} as the version"}

      {:ok, _json} ->
        {:error, "it gave no files"}

      {:error, reason} ->
        {:error, reason}
    end
  end

  # The commit's files download from GitHub
  defp resolve_commit(owner, repo, rev) do
    with {:error, reason} <- ungh(owner, repo, rev),
         Mix.shell().info("""
         Resolving #{rev} at ungh.cc failed (#{reason}), trying GitHub's API\
         """),
         {:error, reason} <- github_api(owner, repo, rev) do
      Mix.raise("Resolving #{rev} of #{owner}/#{repo} failed: #{reason}")
    else
      {:ok, {sha, files}} -> %{rev: sha, files: files, base: raw(owner, repo, sha)}
    end
  end

  defp ungh(owner, repo, rev) do
    case get_json("https://ungh.cc/repos/#{owner}/#{repo}/files/#{encode(rev)}") do
      {:ok, %{"meta" => %{"sha" => sha}, "files" => files}} ->
        # Not submodules, whose mode is 160000
        files =
          for %{"path" => path, "mode" => mode} <- files,
              mode != "160000",
              do: %{path: path, mode: mode}

        commit(sha, files)

      {:ok, _json} ->
        {:error, "it gave no commit"}

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp github_api(owner, repo, rev) do
    api = "https://api.github.com/repos/#{owner}/#{repo}"

    with {:ok, sha} <-
           get(api <> "/commits/#{encode(rev)}", [{"accept", "application/vnd.github.sha"}]),
         {:ok, %{"tree" => tree, "truncated" => false}} <-
           get_json(api <> "/git/trees/#{sha}?recursive=1") do
      # Not submodules, of the "commit" type
      files =
        for %{"type" => "blob", "path" => path, "mode" => mode} <- tree,
            do: %{path: path, mode: mode}

      commit(sha, files)
    else
      {:ok, %{"truncated" => true}} ->
        {:error, "the repository has too many files for GitHub's API"}

      {:ok, _json} ->
        {:error, "it gave no files"}

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp commit(sha, files) do
    if commit?(sha),
      do: {:ok, {sha, files}},
      else: {:error, "it gave #{inspect(sha)} as the commit"}
  end

  defp commit?(rev), do: is_binary(rev) and String.match?(rev, ~r/^[0-9a-f]{40}$/)

  defp short(rev), do: if(commit?(rev), do: binary_part(rev, 0, 7), else: rev)

  defp raw(owner, repo, sha), do: "https://raw.githubusercontent.com/#{owner}/#{repo}/#{sha}"

  # Like Hex's warnings
  defp warn(message), do: Mix.shell().info([:yellow, "warning: ", message])

  ## Downloading

  defp download_file(base, dir, %{path: path, mode: mode}) do
    file = Path.join(dir, path)
    File.mkdir_p!(Path.dirname(file))

    with {:ok, content} <- get("#{base}/#{encode(path)}"),
         :ok <- write(file, content, mode) do
      :ok
    else
      {:error, reason} -> {:error, path, format_error(reason)}
    end
  end

  # A symlink's blob is its target
  defp write(file, target, "120000"), do: File.ln_s(target, file)

  defp write(file, content, mode) do
    with :ok <- File.write(file, content),
         do: if(mode == "100755", do: File.chmod(file, 0o755), else: :ok)
  end

  ## HTTP, with `:httpc`, which Popcorn makes request with the browser's fetch()

  defp get_json(url) do
    with {:ok, body} <- get(url, [{"accept", "application/json"}]) do
      case JSON.decode(body) do
        {:ok, json} -> {:ok, json}
        {:error, _reason} -> {:error, "#{url} didn't give JSON"}
      end
    end
  end

  defp get(url, headers \\ []) do
    headers = for {name, value} <- headers, do: {~c"#{name}", ~c"#{value}"}

    case :httpc.request(:get, {~c"#{url}", headers}, [timeout: @timeout], body_format: :binary) do
      {:ok, {{_version, 200, _reason}, _headers, body}} ->
        {:ok, body}

      {:ok, {{_version, status, _reason}, headers, _body}} ->
        {:error, http_error(status, Map.new(headers))}

      {:error, reason} ->
        {:error, format_error(reason)}
    end
  end

  # GitHub's API's limit for each IP address
  defp http_error(status, %{~c"x-ratelimit-remaining" => ~c"0", ~c"x-ratelimit-reset" => reset})
       when status in [403, 429] do
    reset = reset |> List.to_integer() |> DateTime.from_unix!() |> Calendar.strftime("%H:%M UTC")
    "GitHub's API limit for this network is reached until #{reset}"
  end

  defp http_error(404, _headers), do: "it's not found, or it's private"
  defp http_error(status, _headers), do: "HTTP #{status}"

  defp format_error(reason) when is_binary(reason), do: reason
  defp format_error(reason), do: inspect(reason)

  # Each segment of a path or a ref, so that its characters reach the server
  defp encode(path) do
    path
    |> String.split("/")
    |> Enum.map_join("/", &URI.encode(&1, fn char -> URI.char_unreserved?(char) end))
  end

  ## The lock, as Mix.SCM.Git's, but with a tag rather than its commit when
  ## jsDelivr lists it

  defp checked_out(checkout) do
    case File.read(Path.join(checkout, @checkout_file)) do
      {:ok, content} ->
        [url, rev] = String.split(content, "\n", trim: true)
        {url, rev}

      {:error, _reason} ->
        nil
    end
  end

  defp lock_rev({:git, url, rev, lock_opts}, opts) when is_binary(rev) do
    if url == opts[:git] and lock_opts == lock_opts(opts), do: rev
  end

  defp lock_rev(_lock, _opts), do: nil

  defp lock_opts(opts) do
    lock_opts = Keyword.take(opts, [:branch, :ref, :tag, :sparse, :subdir, :depth])
    if opts[:submodules], do: lock_opts ++ [submodules: true], else: lock_opts
  end
end
