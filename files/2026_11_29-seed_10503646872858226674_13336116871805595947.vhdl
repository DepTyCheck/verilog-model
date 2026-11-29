-- Seed: 10503646872858226674,13336116871805595947

entity xycox is
  port (e : buffer real; x : buffer time; f : inout time_vector(0 downto 4));
end xycox;

architecture txp of xycox is
  
begin
  -- Single-driven assignments
  x <= 003 ps;
  e <= e;
end txp;



-- Seed after: 5726079855927179827,13336116871805595947
