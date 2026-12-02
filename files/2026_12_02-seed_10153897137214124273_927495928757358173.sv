// Seed: 10153897137214124273,927495928757358173

module ug (input wor logic [0:0][4:3][2:0] u, output reg [4:2][0:3] iirsrdrl);
  xnor obmb(iirsrdrl, iirsrdrl, gbbp);
  // warning: implicit conversion of port connection truncates from 12 to 1 bits
  //   reg [4:2][0:3] iirsrdrl -> logic iirsrdrl
  //
  // warning: implicit conversion of port connection truncates from 12 to 1 bits
  //   reg [4:2][0:3] iirsrdrl -> logic iirsrdrl
  
  
  // Multi-driven assignments
  assign gbbp = 'b0;
  assign gbbp = 'b1;
  assign u = '{'b0xz010};
  assign u = u;
endmodule: ug



// Seed after: 10062543061769145082,927495928757358173
