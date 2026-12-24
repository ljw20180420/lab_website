# WebUI

This project has a webUI. The webUI contains a visualizing workflow.

- Remove duplicates in fastq files.
- Demultiplex according to markers like sgRNA (this diffs from data to data).
- Extract alignable parts from fastq reads (this diffs from data to data).
- Align reads chimerically.

The webUI also contains shiny apps for post process and visualization.

The webUI is too heavy to release as conda package. There is a prebuild [github docker package](https://ghcr.io/ljw20180420/rearr). To launch the webUI locally, either clone the repository
```shell
$ git clone https://github.com/ljw20180420/rearr.git
```
or download the latest working [release](https://github.com/ljw20180420/rearr/releases). Then in the project folder, invoke
```shell
$ docker-images/compose.sh
```
The webUI is served at `http://ocalhost:80`.
  - The visualizing workflow is at `http://ocalhost:80/workflow/`.
  - The shiny apps for post process and visualization is at `http://ocalhost:80/shiny/`.
  - The job history of the visualizing workflow can be checked at `http://ocalhost:80/flower/`.

The first running of `docker-images/compose.sh` will pull the following images.

- ghcr.io/ljw20180420/flask_app:latest
- ghcr.io/ljw20180420/rearr:latest
- rabbitmq:latest
- redis:latest
- mher/flower:latest
- nginx:latest

```mermaid
---
title: Network topology
---
flowchart TD
    CW1[celery worker 1] --> RA[rabbitMQ AMQP]
    CW2[celery worker 2] --> RA
    CWDOT[celery worker ...] --> RA
    RD[redis] --> RA
    RA --> FV[flask + vue3] --> WT[waitress] --> NX[nginx]
    RA --> CB[celery beat] 
    RA --> CF[celery flower] --> NX
    SA1[shiny app 1] --> SS[shiny server] --> NX
    SA2[shiny app 2] --> SS
    SADOT[shiny app ...] --> SS
```

A dedicated web server is at [qiangwulab](https://qiangwulab.sjtu.edu.cn).

# TODO

- try to sync
  - `base /rearr` in vue
  - `app.wsgi_app = DispatcherMiddleware(NotFound(), {"/rearr": app.wsgi_app})` in flask
  - `--prefix-url /rearr` in waitress
  - `location /rearr/` in nginx
- use json-schema to define UI in vueflow
- auto UI test
  - vitest
- add database
- github action to deploy to qiangwulab.sjtu.edu.cn
- Deploy to JCloud. Celery flower does not work properly on JCloud. Maybe permission problem.
- asgi is more advance than wsgi
- implement tidymodels (need to install tidymodels in shiny rocker, not install by apt)
- CDN
- Use explicit base in shiny app microHomology
