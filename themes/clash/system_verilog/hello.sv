module hello;
	initial begin
		$display("Hello, Verilator!");
		$finish;
	end

	initial begin
		$dumpfile("hello.fst");
		$dumpvars(0, hello);
	end

endmodule
