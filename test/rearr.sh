#!/bin/bash

cd -- "$(dirname -- "${BASH_SOURCE[0]}")" || exit 1
cd ..

rearr/setup.sh

docker run --rm -d -p 5672:5672 rabbitmq:latest
docker run --rm -d -p 6379:6379 redis:latest

celery -A rearr.tasks:app \
	-b amqp://localhost:5672 \
	--result-backend redis://localhost:6379/0 \
	worker --loglevel=INFO --detach --concurrency 1

# port is 5000
FLASK_USE_PREFIX=1 \
	BROKER_URL=amqp://localhost:5672 \
	RESULT_BACKEND=redis://localhost:6379/0 \
	flask --app rearr.app:app run
