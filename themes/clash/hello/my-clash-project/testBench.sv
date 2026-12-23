module testBench;
	logic CLK;
	logic RST;
	logic EN;
	logic [7:0] DIN;
	logic [7:0] DOUT;

	accum dut (
		.CLK(CLK),
		.RST(RST),
		.EN(EN),
		.DIN(DIN),
		.DOUT(DOUT)
		);

	initial begin
		$dumpfile("testBench.fst");
		$dumpvars(0, testBench);

		CLK = 0;
		RST = 1;
		EN = 1;
		DIN = 0;

		#10;
		RST = 0;

		DIN = 1;
		#10;
		DIN = 2;
		#10;
		DIN = 3;
		#10;
		DIN = 4;
		#10;

		$finish;
	end

	always #5 CLK = ~CLK;

	initial begin
		$monitor("time=%0t DIN=%0d DOUT=%0d", $time, DIN, DOUT);
	end

endmodule
