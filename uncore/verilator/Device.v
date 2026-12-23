import "DPI-C" function void device_io
(
  input  bit  in_req_valid,
  input  int  in_req_bits_addr,
  input  int  in_req_bits_len,
  input  int  in_req_bits_data,
  input  byte in_req_bits_func,
  input  byte in_req_bits_strb,
  output int  in_resp_bits_data
);

// Simulation-only AXI4 slave. The DPI interface remains a single aligned
// SRAM-like word access. Each accepted burst beat invokes it exactly once.
module Device(
  input clock, reset,
  input axi_ar_valid, axi_aw_valid, axi_w_valid, axi_r_ready, axi_b_ready,
  output axi_ar_ready, axi_aw_ready, axi_w_ready,
  input [2:0] axi_ar_id, axi_aw_id, axi_ar_size, axi_aw_size,
  input [31:0] axi_ar_addr, axi_aw_addr, axi_w_data,
  input [7:0] axi_ar_len, axi_aw_len,
  input [1:0] axi_ar_burst, axi_aw_burst,
  input axi_ar_lock, axi_aw_lock, axi_w_last,
  input [3:0] axi_ar_cache, axi_aw_cache, axi_ar_region, axi_aw_region,
              axi_ar_qos, axi_aw_qos, axi_w_strb,
  input [2:0] axi_ar_prot, axi_aw_prot,
  input [4:0] axi_ar_user, axi_aw_user, axi_w_user,
  output reg axi_r_valid, axi_r_last, axi_b_valid,
  output reg [31:0] axi_r_data,
  output reg [2:0] axi_r_id, axi_b_id,
  output [1:0] axi_r_resp, axi_b_resp,
  output [4:0] axi_r_user, axi_b_user
);

  reg reading, writing, buffered, last;
  reg [31:0] raddr, waddr, data;
  reg [7:0] rleft, wleft;
  reg [2:0] rsize, wsize;
  reg [3:0] strb;
  int result;

  assign axi_r_resp = 0;
  assign axi_b_resp = 0;
  assign axi_r_user = 0;
  assign axi_b_user = 0;

  // Optional deterministic backpressure exercises channel independence.
  wire [4:0] allow;
`ifdef WOOP_AXI_STALL
  reg [15:0] lfsr;
  always @(posedge clock)
    lfsr <= reset ? 16'hace1 :
      {lfsr[14:0], lfsr[15] ^ lfsr[13] ^ lfsr[12] ^ lfsr[10]};
  assign allow = lfsr[4:0];
`else
  assign allow = 5'b11111;
`endif

  wire write_word = writing && buffered && allow[3];
  wire read_word = reading && (!axi_r_valid || axi_r_ready) &&
                   !write_word && allow[4];
  assign axi_ar_ready = !reading && !axi_r_valid && allow[0];
  assign axi_aw_ready = !writing && !axi_b_valid && allow[1];
  assign axi_w_ready = (!buffered || write_word) && allow[2];

  always @(posedge clock) begin
    if (reset) begin
      reading <= 0;
      writing <= 0;
      buffered <= 0;
      axi_r_valid <= 0;
      axi_b_valid <= 0;
    end else begin
      if (axi_r_valid && axi_r_ready) axi_r_valid <= 0;
      if (axi_b_valid && axi_b_ready) axi_b_valid <= 0;
      if (axi_ar_valid && axi_ar_ready) begin
        if (axi_ar_burst != 1 || axi_ar_size > 2) $fatal(1, "Unsupported AR");
        reading <= 1;
        raddr <= axi_ar_addr;
        rleft <= axi_ar_len;
        rsize <= axi_ar_size;
        axi_r_id <= axi_ar_id;
      end
      if (axi_aw_valid && axi_aw_ready) begin
        if (axi_aw_burst != 1 || axi_aw_size > 2) $fatal(1, "Unsupported AW");
        writing <= 1;
        waddr <= axi_aw_addr;
        wleft <= axi_aw_len;
        wsize <= axi_aw_size;
        axi_b_id <= axi_aw_id;
      end
      if (write_word) begin
        if (last != (wleft == 0)) $fatal(1, "WLAST disagrees with AWLEN");
        device_io(1, {waddr[31:2], 2'b0}, (1 << wsize) - 1,
                  data, 1, {4'b0, strb}, result);
        buffered <= 0;
        waddr <= waddr + (1 << wsize);
        wleft <= wleft - 1;
        if (last) begin
          writing <= 0;
          axi_b_valid <= 1;
        end
      end
      // W can arrive before AW. Replace a consumed beat on the same edge.
      if (axi_w_valid && axi_w_ready) begin
        buffered <= 1;
        data <= axi_w_data;
        strb <= axi_w_strb;
        last <= axi_w_last;
      end
      if (read_word) begin
        device_io(1, {raddr[31:2], 2'b0}, (1 << rsize) - 1, 0, 0, 0, result);
        axi_r_valid <= 1;
        axi_r_data <= result;
        axi_r_last <= rleft == 0;
        reading <= rleft != 0;
        raddr <= raddr + (1 << rsize);
        rleft <= rleft - 1;
      end
    end
  end
endmodule
