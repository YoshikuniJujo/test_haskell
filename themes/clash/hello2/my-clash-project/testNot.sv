module not_testbench;
	logic[3:0] din;
	logic[3:0] dout;

	topEntity dut (
		.x(din),
		.result(dout) );

	initial begin
		$dumpfile("not.fst");
		$dumpvars(0, not_testbench);

		for (int i = 0; i < 16; i ++) begin
			din = 4'(i);
			#10;
			$display("din=%b dout=%b", din, dout);

			if (dout !== ~din) begin
				$display("ERROR!");
				$stop;
			end
		end
		$finish;
	end
endmodule
