-- Seed: 10103228409082157803,12666732293717370003

entity uzyyfzvsv is
  port (iyzofthir : buffer real; tqbjlco : in time);
end uzyyfzvsv;

architecture ljudqp of uzyyfzvsv is
  
begin
  -- Single-driven assignments
  iyzofthir <= iyzofthir;
end ljudqp;

entity msb is
  port (dwevpvww : inout real);
end msb;

architecture jweqfwgwm of msb is
  
begin
  -- Single-driven assignments
  dwevpvww <= 2#110.1_0_0_1#;
end jweqfwgwm;

library ieee;
use ieee.std_logic_1164.all;

entity byntdmv is
  port (dqcspmayq : linkage real; tzm : in std_logic_vector(3 to 1));
end byntdmv;

architecture rqciiacmo of byntdmv is
  signal wcgt : real;
  signal mcdqg : real;
  signal tudeq : time;
  signal equtfxwq : real;
  signal xxrzcpixa : real;
begin
  cqkrk : entity work.msb
    port map (dwevpvww => xxrzcpixa);
  mwce : entity work.uzyyfzvsv
    port map (iyzofthir => equtfxwq, tqbjlco => tudeq);
  irhjjncm : entity work.msb
    port map (dwevpvww => mcdqg);
  nvixgd : entity work.uzyyfzvsv
    port map (iyzofthir => wcgt, tqbjlco => tudeq);
  
  -- Single-driven assignments
  tudeq <= 3 min;
end rqciiacmo;



-- Seed after: 16473982954227986662,12666732293717370003
