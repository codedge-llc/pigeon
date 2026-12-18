defmodule Pigeon.ProxyTest do
  use ExUnit.Case, async: true

  @apns [
    mode: :dev,
    cert: File.read!("test/support/FakeAPNSCert.pem"),
    key: File.read!("test/support/FakeAPNSKey.pem")
  ]
  @jwt [
    mode: :dev,
    key: File.read!("test/support/FakeAPNSAuthKey.p8"),
    key_identifier: "ABC1234567",
    team_id: "DEF1234567"
  ]
  @fcm [auth: PigeonTest.Goth, project_id: "example"]

  test "configs default to no proxy" do
    assert Pigeon.APNS.Config.new(@apns).proxy == nil
    assert Pigeon.APNS.JWTConfig.new(@jwt).proxy == nil
    assert Pigeon.FCM.Config.new(@fcm).proxy == nil
    assert Pigeon.FCM.Config.new(@fcm).proxy_headers == []
  end

  test "APNS and FCM connect through the proxy" do
    auth = [proxy_headers: [{"proxy-authorization", "Basic dXNlcjpwYXNz"}]]

    for {config, authority} <- [
          {Pigeon.APNS.Config.new(@apns ++ [proxy: fake_proxy()] ++ auth),
           "api.development.push.apple.com:443"},
          {Pigeon.APNS.JWTConfig.new(@jwt ++ [proxy: fake_proxy()] ++ auth),
           "api.development.push.apple.com:443"},
          {Pigeon.FCM.Config.new(@fcm ++ [proxy: fake_proxy()] ++ auth),
           "fcm.googleapis.com:443"}
        ] do
      assert {:error, _} = Pigeon.Configurable.connect(config)
      assert_receive {:proxy_request, request}, 5_000
      assert request =~ "CONNECT #{authority} HTTP/1.1"
      assert request =~ "proxy-authorization: Basic dXNlcjpwYXNz"
    end
  end

  # Accepts one connection, reports the request it got, and refuses the tunnel.
  defp fake_proxy do
    {:ok, listener} = :gen_tcp.listen(0, [:binary, active: false])
    {:ok, port} = :inet.port(listener)
    test = self()

    spawn_link(fn ->
      {:ok, socket} = :gen_tcp.accept(listener, 5_000)
      {:ok, request} = :gen_tcp.recv(socket, 0, 5_000)
      send(test, {:proxy_request, request})

      :gen_tcp.send(
        socket,
        "HTTP/1.1 502 Bad Gateway\r\ncontent-length: 0\r\n\r\n"
      )

      :gen_tcp.close(socket)
    end)

    {:http, "127.0.0.1", port, []}
  end
end
