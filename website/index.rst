BenchPlot
=========

A grammar of benchmark visualization in R. Choose one of six plotting options, each with its own usage and display guide. They share explicit scores, independent visual encodings and publication-ready export.

Example figures
---------------

.. raw:: html
   :file: home-figures.html

.. list-table:: Choose a plotting option
   :header-rows: 1
   :widths: 25 35 40

   * - Option
     - Arrangement
     - Use it for
   * - :doc:`Benchmark table </articles/benchmark-table>`
     - Methods in rows; grouped metrics in columns
     - Mixed bars, labelled bubbles and metadata
   * - :doc:`Criterion matrix </articles/criterion-matrix>`
     - Criteria in rows; methods in columns
     - Dense criterion scores, category strips and summary rows
   * - :doc:`Sectioned symbol plot </articles/sectioned-symbols>`
     - Methods in dataset sections; shared metric columns
     - Repeated datasets and progressively squarer score symbols
   * - :doc:`Boxplot panels </articles/boxplot-panels>`
     - Method rows with horizontal boxplots and overlaid runs
     - Comparing spread, individual observations and overall rank
   * - :doc:`Ridgeline panels </articles/ridgeline-panels>`
     - Grouped density, bar and summary panels aligned by method
     - Comparing distributions and scalar scores together
   * - :doc:`Labelled dot grid </articles/dot-grid>`
     - Method rows and equal-sized dots with raw labels
     - Reading exact scores and comparing values within a metric

Getting started
---------------

* :doc:`Installation </articles/installation>` — install BenchPlot and optional output readers.
* :doc:`Quickstart </articles/benchplot>` — build and save your first benchmark figure.

Guides
------

* :doc:`Workflow </articles/workflow>` — prepare data, define scores, audit mappings and export results.
* :doc:`Benchmark table </articles/benchmark-table>` — data, composition, display, legends and export for the table option.
* :doc:`Criterion matrix </articles/criterion-matrix>` — data, composition, display, legends and export for the matrix option.
* :doc:`Sectioned symbol plot </articles/sectioned-symbols>` — data, scoring, progressive symbols, display, legends and export for the sectioned option.
* :doc:`Boxplot panels </articles/boxplot-panels>` — repeated observations, raw-value axes and numeric badges.
* :doc:`Ridgeline panels </articles/ridgeline-panels>` — density curves, scalar bars and independently encoded summaries.
* :doc:`Labelled dot grid </articles/dot-grid>` — centred raw values, coloured dots and dashed row rules.
* :doc:`Customization options </articles/customization>` — every public control with code and a resulting plot.

Reference
---------

* :doc:`API </reference/index>` — function signatures, arguments and examples.

Project
-------

* :doc:`Release notes </news/index>`
* :doc:`Contributing </articles/contributing>`
* :doc:`Citation </articles/citation>`
* `GitHub <https://github.com/EthanShenx/BenchPlot>`_
