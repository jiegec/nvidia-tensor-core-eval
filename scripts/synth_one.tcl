# Synthesize one combinational DotUnit.
# argv: <sv file> <out dir> <top>
set sv  [lindex $argv 0]
set out [lindex $argv 1]
set top [lindex $argv 2]

file mkdir $out
cd $out

read_verilog -sv $sv
synth_design -top $top -part xc7a200tfbg676-1 -flatten_hierarchy full
report_utilization -file util.rpt
report_timing -from [all_inputs] -to [all_outputs] -max_paths 3 -file timing.rpt
set paths [get_timing_paths -max_paths 1 -delay_type max]
set fp [open summary.txt w]
if {[llength $paths] > 0} {
  puts $fp "datapath_ns [get_property DATAPATH_DELAY $paths]"
  puts $fp "logic_levels [get_property LOGIC_LEVELS $paths]"
} else {
  puts $fp "datapath_ns NA"
  puts $fp "logic_levels NA"
}
close $fp
puts "SYNTH_DONE"
