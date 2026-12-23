FROM rocker/shiny:4.4.1

RUN apt-get update && apt-get install -y --no-install-recommends \
    python3 \
    python3-pip \
    libssl-dev \
    libcurl4-openssl-dev \
    libxml2-dev \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app

COPY requirements.txt .
RUN pip3 install --no-cache-dir --break-system-packages -r requirements.txt

RUN R -e "install.packages(c('shiny', 'bslib', 'leaflet', 'dplyr', 'DT', 'plotly', 'htmltools', 'jsonlite'), repos='https://cloud.r-project.org')"

COPY . .

RUN python3 solve.py && python3 tests/test_solution.py

EXPOSE 3838

CMD ["R", "-e", "shiny::runApp('/app/app.R', host='0.0.0.0', port=3838)"]
