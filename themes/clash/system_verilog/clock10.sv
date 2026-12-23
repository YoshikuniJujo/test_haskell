module hello;
	reg clk;

	initial begin
		$dumpfile("clock10.fst");
		$dumpvars(0, hello);

		clk = 0;
		repeat (10) begin
			#5 clk = ~clk;
		end

		$finish;
	end
endmodule
