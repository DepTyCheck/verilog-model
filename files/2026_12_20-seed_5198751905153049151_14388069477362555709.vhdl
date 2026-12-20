-- Seed: 5198751905153049151,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity tc is
  port (oc : inout integer; gblseqo : buffer std_logic);
end tc;

architecture gwyueedwv of tc is
  
begin
  -- Single-driven assignments
  oc <= oc;
  
  -- Multi-driven assignments
  gblseqo <= gblseqo;
  gblseqo <= gblseqo;
  gblseqo <= gblseqo;
  gblseqo <= 'X';
end gwyueedwv;



-- Seed after: 7098077488758975955,14388069477362555709
