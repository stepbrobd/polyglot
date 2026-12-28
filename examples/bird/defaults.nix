{
  services.bird.settings = {
    hostname = "edge-paris";
    define.RESTART_WAIT = 90;
    graceful-restart-wait.symbol = "RESTART_WAIT";
    log = [
      { destination = "stderr"; mask = "all"; }
      { destination = "syslog"; mask = "all"; }
    ];
    debug.protocols = "off";
  };
}
