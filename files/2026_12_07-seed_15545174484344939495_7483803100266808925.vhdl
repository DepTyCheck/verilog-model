-- Seed: 15545174484344939495,7483803100266808925

entity zhe is
  port (hsh : inout real; wsu : inout time);
end zhe;

architecture trpf of zhe is
  
begin
  -- Single-driven assignments
  wsu <= 16#7# ns;
  hsh <= 343.2;
end trpf;



-- Seed after: 8363154828142316377,7483803100266808925
