
gnuplot 

# plot "out.dat" using 1:2 , "out2.dat" using 1:2 with linespoints pt 7 ps 1.5 lc "blue" title "collinear-1" , "out3.dat" using 1:2 with linespoints pt 7 ps 1.5 lc "red" title "collinear-2" 

set size ratio -1
set grid

do for [i=101:148] {
    file2 = sprintf("plot%d.dat", i)
    plot "out.dat" using 1:2 , \
         file2 using 1:2 with lines lw 2 title file2
    pause mouse "Click plot window or press a key for next file..."
}
