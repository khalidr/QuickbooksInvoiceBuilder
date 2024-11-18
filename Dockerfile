FROM sbtscala/scala-sbt:eclipse-temurin-alpine-17.0.13_11_1.10.5_3.5.2
RUN mkdir -p /app/src
ADD src/main /app/src/main
COPY build.sbt /app
WORKDIR /app
CMD ["bash"]