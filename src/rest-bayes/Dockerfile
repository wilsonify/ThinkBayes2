FROM python:3-alpine

RUN mkdir -p /usr/src/app
WORKDIR /usr/src/app

COPY requirements.txt /usr/src/app/

RUN pip3 install --no-cache-dir --only-binary :all: -r requirements.txt

COPY rest_bayes /usr/src/app/rest_bayes

RUN adduser -D -u 1000 appuser && chown -R appuser /usr/src/app
USER appuser

EXPOSE 8080

ENTRYPOINT ["python3"]

CMD ["-m", "rest_bayes"]