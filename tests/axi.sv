// Drive the real simulation adapter independently of the processor.
module axi_test;
  bit clock, reset = 1;
  always #1 clock = ~clock;
  bit aw, w, ar, bready, rready, last;
  bit [31:0] data;
  wire awready, wready, arready, b, r, rlast;
  wire [2:0] bid, rid;
  wire [31:0] rdata;
  wire [1:0] bresp, rresp;

  Device dut(
    .clock, .reset,
    .axi_aw_valid(aw), .axi_aw_ready(awready), .axi_aw_addr(32'h1000),
    .axi_aw_id(3'd5), .axi_aw_len(8'd3), .axi_aw_size(3'd2), .axi_aw_burst(2'd1),
    .axi_aw_lock(0), .axi_aw_region(0), .axi_aw_prot(0), .axi_aw_qos(0),
    .axi_aw_cache(0), .axi_aw_user(0),
    .axi_w_valid(w), .axi_w_ready(wready), .axi_w_data(data),
    .axi_w_strb(4'hf), .axi_w_last(last), .axi_w_user(0),
    .axi_b_valid(b), .axi_b_ready(bready), .axi_b_id(bid), .axi_b_resp(bresp), .axi_b_user(),
    .axi_ar_valid(ar), .axi_ar_ready(arready), .axi_ar_addr(32'h1000),
    .axi_ar_id(3'd3), .axi_ar_len(8'd3), .axi_ar_size(3'd2), .axi_ar_burst(2'd1),
    .axi_ar_lock(0), .axi_ar_region(0), .axi_ar_prot(0), .axi_ar_qos(0),
    .axi_ar_cache(0), .axi_ar_user(0),
    .axi_r_valid(r), .axi_r_ready(rready), .axi_r_data(rdata),
    .axi_r_last(rlast), .axi_r_id(rid), .axi_r_resp(rresp), .axi_r_user()
  );

  task automatic address;
    aw = 1;
    do @(posedge clock); while (!awready);
    @(negedge clock);
    aw = 0;
  endtask

  task automatic beat(input int value, input bit finalBeat);
    data = value;
    last = finalBeat;
    w = 1;
    do @(posedge clock); while (!wready);
    @(negedge clock);
    w = 0;
  endtask

  initial begin
    repeat (500) @(posedge clock);
    $fatal(1, "AXI handshake timeout");
  end

  initial begin
    repeat (2) @(negedge clock);
    reset = 0;
    for (int pass = 0; pass < 2; pass++) begin
      if (pass == 0) begin
        beat(10, 0);
        repeat (3) @(negedge clock);
        address();
      end else begin
        address();
        repeat (3) @(negedge clock);
        beat(20, 0);
      end
      for (int n = 1; n < 4; n++) beat(10 * (pass + 1) + n, n == 3);
      while (!b) @(negedge clock);
      repeat (4) begin
        if (!b || bid != 5 || bresp != 0) $fatal(1, "B changed under stall");
        @(negedge clock);
      end
      bready = 1;
      @(negedge clock);
      bready = 0;
      ar = 1;
      do @(posedge clock); while (!arready);
      @(negedge clock);
      ar = 0;
      for (int n = 0; n < 4; n++) begin
        while (!r) @(negedge clock);
        repeat (3) begin
          if (!r || rid != 3 || rresp != 0 || rlast != (n == 3) ||
              rdata != 10 * (pass + 1) + n) $fatal(1, "Bad R beat %0d", n);
          @(negedge clock);
        end
        rready = 1;
        @(negedge clock);
        rready = 0;
      end
      if (r || b) $fatal(1, "Duplicate response");
    end
    $display("AXI adapter PASS");
    $finish;
  end
endmodule
