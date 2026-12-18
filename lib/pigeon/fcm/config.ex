defmodule Pigeon.FCM.Config do
  @moduledoc false

  defstruct auth: nil,
            ping_period: 600_000,
            project_id: nil,
            proxy: nil,
            proxy_headers: [],
            uri: ~c"fcm.googleapis.com",
            port: 443

  @typedoc """
  The name, or custom module, of your Goth implementation, e.g. `YourApp.Goth`.

  This is passed directly to `Goth.fetch!/1`.
  """
  @type auth :: module() | term()

  @type t :: %__MODULE__{
          auth: nil | auth(),
          ping_period: pos_integer(),
          project_id: nil | String.t(),
          proxy: tuple | nil,
          proxy_headers: [{String.t(), String.t()}],
          uri: String.t(),
          port: pos_integer()
        }

  @doc ~S"""
  Returns a new `FCM.Config` with given `opts`.

  ## Examples

      iex> Pigeon.FCM.Config.new(
      ...>   auth: YourApp.Goth,
      ...>   project_id: "example-project"
      ...> )
      %Pigeon.FCM.Config{
        auth: YourApp.Goth,
        ping_period: 600_000,
        port: 443,
        project_id: "example-project",
        proxy: nil,
        proxy_headers: [],
        uri: ~c"fcm.googleapis.com"
      }
  """
  def new(opts) do
    opts = Map.new(opts)

    %__MODULE__{
      auth: opts[:auth],
      ping_period: Map.get(opts, :ping_period, 600_000),
      port: Map.get(opts, :port, 443),
      project_id: opts[:project_id],
      proxy: opts[:proxy],
      proxy_headers: Map.get(opts, :proxy_headers, []),
      uri: Map.get(opts, :uri, ~c"fcm.googleapis.com")
    }
  end
end

defimpl Pigeon.Configurable, for: Pigeon.FCM.Config do
  @moduledoc false

  alias Pigeon.Encodable

  # Configurable Callbacks

  @spec connect(any) :: {:ok, Mint.HTTP2.t()} | {:error, Exception.t()}
  def connect(%@for{uri: uri, port: port} = config) do
    {:ok, options} = connect_socket_options(config)

    client_settings = [
      initial_window_size: round(:math.pow(2, 31) - 1),
      max_frame_size: round(:math.pow(2, 24) - 1)
    ]

    opts = [
      protocols: [:http2],
      transport_opts: options,
      client_settings: client_settings
    ]

    Mint.HTTP.connect(:https, to_string(uri), port, put_proxy(opts, config))
  end

  defp put_proxy(opts, %{proxy: nil}), do: opts

  defp put_proxy(opts, %{proxy: proxy, proxy_headers: headers}),
    do: [proxy: proxy, proxy_headers: headers] ++ opts

  def connect_socket_options(config) do
    opts =
      [
        {:active, :once},
        {:packet, :raw},
        {:reuseaddr, true},
        {:alpn_advertised_protocols, [<<"h2">>]}
      ]
      |> add_port(config)

    {:ok, opts}
  end

  def add_port(opts, %@for{port: 443}), do: opts
  def add_port(opts, %@for{port: port}), do: [{:port, port} | opts]

  def push_headers(
        config,
        _notification,
        _opts
      ) do
    token = Goth.fetch!(config.auth)

    [
      {"accept", "application/json"},
      {"authorization", "#{token.type} #{token.token}"},
      {"content-type", "application/json"}
    ]
  end

  def push_payload(_config, notification, _opts) do
    Encodable.binary_payload(notification)
  end

  def ping_period(%@for{ping_period: period}), do: period

  def close(_config) do
  end

  def validate!(config) do
    config
    |> Map.from_struct()
    |> Enum.each(&do_validate!(&1, config))
  end

  defp do_validate!({:auth, mod}, config)
       when not is_atom(mod) or is_nil(mod) do
    raise Pigeon.ConfigError,
      reason: "attempted to start without valid :auth module",
      config: config
  end

  defp do_validate!({:project_id, value}, config) when not is_binary(value) do
    raise Pigeon.ConfigError,
      reason: "attempted to start without valid :project_id",
      config: config
  end

  defp do_validate!({:ping_period, value}, config)
       when not is_integer(value) or value <= 0 do
    raise Pigeon.ConfigError,
      reason: "attempted to start without valid :ping_period",
      config: config
  end

  defp do_validate!({_key, _value}, _config), do: :ok
end
