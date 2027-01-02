module top (
	input logic clk_25mhz,
	input logic[6:0] btn,
	output logic [7:0] led
	);

	localparam int CTR_WIDTH = 32;

	logic [CTR_WIDTH-1:0] ctr = '0;

	always_ff @(posedge clk_25mhz) begin
		ctr <= ctr + 1;

		led[7] <= 1'b1;
		led[6] <= btn[1];
		led[5:0] <= ctr[30:25];
	end

endmodule
