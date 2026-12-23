module counter_tb;
	logic clk;
	logic reset;
	logic [3:0] count;

	counter dut (
		.clk(clk),
		.reset(reset),
		.count(count) );

	initial begin
		$dumpfile("counter.fst");
		$dumpvars(0, counter_tb);

		clk = 0;
		reset = 1;

		repeat (2) begin
			#5 clk = ~clk;
		end

		reset = 0;

		repeat (20) begin
			#5 clk = ~clk;
		end

		$finish;
	end
endmodule
