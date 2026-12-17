// Seed: 4698098434517575507,11855959985931486603

module tmknq (input realtime tdmko, inout wire logic rtsgh [0:3][4:0], input tri logic [3:0] hvnrrtixaw);
  xnor wjxghz(zktnkdi, tdmko, tfp);
  // warning: implicit conversion of port connection truncates from 64 to 1 bits
  // warning: implicit conversion changes signedness from signed to unsigned
  //   realtime tdmko -> logic tdmko
  
  xor soyrhcwc(rhafbxl, jowmoyz, qzi);
  
  nand yr(tu, tdmko, vwvtxn);
  // warning: implicit conversion of port connection truncates from 64 to 1 bits
  // warning: implicit conversion changes signedness from signed to unsigned
  //   realtime tdmko -> logic tdmko
  
  xnor fbwbfrpk(tu, qejetyjdsx, hvnrrtixaw);
  // warning: implicit conversion of port connection truncates from 4 to 1 bits
  //   tri logic [3:0] hvnrrtixaw -> logic hvnrrtixaw
  
  
  // Multi-driven assignments
  assign qzi = zktnkdi;
  assign rhafbxl = tu;
endmodule: tmknq

module w ();
  // Unpacked net declarations
  wire logic gixzw [0:3][4:0];
  
  tmknq m(.tdmko(kcwol), .rtsgh(gixzw), .hvnrrtixaw(kcwol));
  // warning: implicit conversion of port connection expands from 1 to 64 bits
  // warning: implicit conversion changes signedness from unsigned to signed
  //   wire logic kcwol -> realtime tdmko
  //
  // warning: implicit conversion of port connection expands from 1 to 4 bits
  //   wire logic kcwol -> tri logic [3:0] hvnrrtixaw
  
  
  // Multi-driven assignments
  assign kcwol = 'bz;
  assign kcwol = kcwol;
endmodule: w



// Seed after: 12119110947491735494,11855959985931486603
