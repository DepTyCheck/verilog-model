// Seed: 15456073021398617397,12289522843407903647

module pe (output wor logic v [3:2][4:3]);
  // Multi-driven assignments
  assign v = '{'{'b1,'b0},'{'b1,'bz}};
  assign v = v;
  assign v = v;
endmodule: pe



// Seed after: 15084354546507485124,12289522843407903647
