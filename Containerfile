# The snallo server, with the web client. Run `sbt server/stage` first.
#
# Mount the settings at /etc/snallo/snallo.conf and a directory for the data at /data. The settings should have
#   server.host=0.0.0.0
#   server.dataDir=/data
# and the port should then only be published to a proxy on the same machine.
FROM docker.io/library/eclipse-temurin:25-jre-noble

COPY server/target/app/ /opt/snallo/

# Not root, not even inside the container.
USER 1000:1000
WORKDIR /data

# Snallo needs little memory. If there is not enough, it is better to stop and be started again than to go on half alive.
ENTRYPOINT ["java", "-Xmx64m", "-XX:+UseSerialGC", "-XX:MaxMetaspaceSize=64m", "-XX:ReservedCodeCacheSize=48m", \
  "-XX:+ExitOnOutOfMemoryError", "--sun-misc-unsafe-memory-access=allow", \
  "-cp", "/opt/snallo/*", "snallo.server.Main", "--config", "/etc/snallo/snallo.conf"]
CMD ["run"]
