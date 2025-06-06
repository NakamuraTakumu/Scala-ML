package learner.utils

import org.jfree.chart.{ChartPanel, JFreeChart}
import org.jfree.chart.axis.{LogAxis, NumberAxis}
import org.jfree.chart.plot.{PlotOrientation, XYPlot}
import org.jfree.chart.renderer.xy.XYLineAndShapeRenderer
import org.jfree.data.xy.{XYSeries, XYSeriesCollection}

import javax.swing.{JFrame, WindowConstants}

object Plot {
  def plotSingleValuePrediction(desired_func: Double => Double, model: Double => Double, start: Double = 0, end: Double = 1, samples: Int = 1000): Unit = {
    //グラフの作成
    val frame = new JFrame()
    frame.setDefaultCloseOperation(WindowConstants.EXIT_ON_CLOSE)
    frame.setBounds(10, 10, 500, 500)
    frame.setTitle("SingleValuePrediction")

    val start = 0
    val end = 1
    val samples = 1000

    val series_ans = new XYSeries("ans")
    val series_pred = new XYSeries("pred")

    val step = (end - start).toDouble / (samples - 1).toDouble
    0.until(samples).foreach(i => {
      val x = start + (step * i)
      series_ans.add(x, desired_func(x))
      series_pred.add(x, model(x))
    })

    val series = new XYSeriesCollection();
    series.addSeries(series_ans)
    series.addSeries(series_pred)

    val xAxis = new NumberAxis("input")
    xAxis.setAutoRangeIncludesZero(false)
    val yAxis = new NumberAxis("output")
    val plot = new XYPlot()
    plot.setDomainAxis(xAxis)
    plot.setRangeAxis(yAxis)
    plot.setOrientation(PlotOrientation.VERTICAL)
    plot.setDataset(0, series)
    plot.setRenderer(0, new XYLineAndShapeRenderer(true, false))

    val c = new JFreeChart("SingleValuePrediction", JFreeChart.DEFAULT_TITLE_FONT, plot, true);
    frame.getContentPane.add(new ChartPanel(c))
    frame.setVisible(true)
  }

  def plotlosses[N <: Int : toI, Graphs <: Int : toI](sizedArray: SizedArray[Graphs, (String, SizedArray[N, Double])]): Unit = {
    //グラフの作成
    val frame = new JFrame()
    frame.setDefaultCloseOperation(WindowConstants.EXIT_ON_CLOSE)
    frame.setBounds(10, 10, 500, 500)
    frame.setTitle("Losses")

    val serieses = new XYSeriesCollection();
    sizedArray.array.foreach(x => {
      val series = new XYSeries(x._1)
      Range(0, toI[N]).foreach(times => {
        series.add(times, x._2(Idx[N](times)))
      })
      serieses.addSeries(series)
    })

    val xAxis = new NumberAxis("TrainingTimes")
    xAxis.setAutoRangeIncludesZero(false)
    val yAxis = new LogAxis("Loss")
    val plot = new XYPlot()
    plot.setDomainAxis(xAxis)
    plot.setRangeAxis(yAxis)
    plot.setOrientation(PlotOrientation.VERTICAL)
    plot.setDataset(0, serieses)
    plot.setRenderer(0, new XYLineAndShapeRenderer(true, false))

    val c = new JFreeChart("Losses", JFreeChart.DEFAULT_TITLE_FONT, plot, true);
    frame.getContentPane.add(new ChartPanel(c))
    frame.setVisible(true)
  }
}
