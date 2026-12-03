# generates index files

    <!doctype html>
    <html>
      <head>
        <link rel="stylesheet" href="pagedtable-1.1/pagedtable.css">
        <script language="javascript" src="pagedtable-1.1/pagedtable.js"></script>
        <link rel="stylesheet" href="highlight.js-9.15.9/qtcreator_light.css">
        <script src="highlight.js-9.15.9/highlight.js"></script>
        <style>
          body {
            font-size: 16px;
            font-family: 'Lato', sans-serif;
            color: #333;
          }
          section {
            border-left: solid 6px #dddddd;
            padding: 0.5em 0 0.5em 10px;
            margin-bottom: 1em;
          }
          pre {
            margin: 0;
            padding: 1em;
          }
          h3 {
            font-weight: normal;
            color: #888;
            margin: 0 0 0.5em 0;
          }
        </style>
      </head>
      <body>
    
        <section>
           <h3>TEST/test</h3>
           <p>
             <b>Last updated from R:</b> 2021-11-11 11:39:56 &bull;
             <b>Format:</b> rds &bull;
             <b>API:</b> v1.0
           </p>
           <p>Some simple data to test with</p>
           <p>Download data: <a href="test.csv">test.csv</a></p>
           <details>
             <summary>Raw metadata</summary>
             <pre>file: test.csv
    file_size: 2908.0
    pin_hash: 77fee172a9275a62
    type: rds
    title: 'test: a pinned 2 x 2 data frame'
    description: Some simple data to test with
    urls:
    - https://posit.co/
    - https://www.tidyverse.org/
    created: 20211111T113956Z
    api_version: '1.0'
    user:
      my_meta: User defined metadata
    </pre>
           </details>
        </section>
    
        <section style="">
          <h3>Learn more about this pin at:</h3>
          <p><a href="https://posit.co/">https://posit.co/</a>, <a href="https://www.tidyverse.org/">https://www.tidyverse.org/</a></p>
        </section>
    
        <section>
          <h3>R Code</h3>
            <pre id="pin-r" class="pin-code"><code class="r">library(pins)
    board <- board_connect(auth = "envvar")
    pin_read(board, "TEST/test")</code></pre>
          <script type="text/javascript">
            hljs.registerLanguage("r", highlight_r);
            hljs.registerLanguage("python", highlight_python);
            hljs.initHighlightingOnLoad();
          </script>
        </section>
    
        <section style="display:none">
          <h3>Python Code</h3>
            <pre id="pin-python" class="pin-code"><code class="python">import pins
    from dotenv import load_dotenv
    load_dotenv()
    
    board = pins.board_connect()
    board.pin_read(board, "TEST/test")</code></pre>
        </section>
    
        <section style="">
          <h3>Preview <small>(up to 100 rows)</small></h3>
          <div data-pagedtable style="height: 25em;">
            <script data-pagedtable-source type="application/json">
              {"data":[{"x":1,"y":2},{"x":2,"y":1}],"columns":[{"name":"x","label":"x","align":"right","type":""},{"name":"y","label":"y","align":"right","type":""}],"options":{"columns":{"max":10},"rows":{"min":1,"total":2}}}
            </script>
          </div>
        </section>
      </body>
    </html>

# generates preview data

    Code
      df <- data.frame(x = 1:2, y = c("a", "b"), stringsAsFactors = FALSE)
      preview_json(rsc_bundle_preview_data(df))
    Output
      {
        "data": [
          {
            "x": 1,
            "y": "a"
          },
          {
            "x": 2,
            "y": "b"
          }
        ],
        "columns": [
          {
            "name": "x",
            "label": "x",
            "align": "right",
            "type": ""
          },
          {
            "name": "y",
            "label": "y",
            "align": "left",
            "type": ""
          }
        ],
        "options": {
          "columns": {
            "max": 10
          },
          "rows": {
            "min": 1,
            "total": 2
          }
        }
      } 
    Code
      preview_json(rsc_bundle_preview_data(df, preview = FALSE))
    Output
      {
        "data": [],
        "columns": []
      } 

---

    Code
      preview_json(rsc_bundle_preview_data(NULL))
    Output
      {
        "data": [],
        "columns": []
      } 

