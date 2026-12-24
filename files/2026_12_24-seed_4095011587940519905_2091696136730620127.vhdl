-- Seed: 4095011587940519905,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity ku is
  port (g : linkage std_logic; bksmfdn : inout std_logic_vector(4 to 0); srw : buffer boolean_vector(2 downto 3));
end ku;

architecture qaxpvyy of ku is
  
begin
  -- Single-driven assignments
  srw <= srw;
  
  -- Multi-driven assignments
  bksmfdn <= (others => '0');
  bksmfdn <= bksmfdn;
end qaxpvyy;

entity wmchtqzil is
  port (enaorbfqq : linkage time_vector(3 downto 1));
end wmchtqzil;

library ieee;
use ieee.std_logic_1164.all;

architecture kodrvigc of wmchtqzil is
  signal w : boolean_vector(2 downto 3);
  signal y : std_logic_vector(4 to 0);
  signal ev : std_logic;
  signal rwowjkdr : boolean_vector(2 downto 3);
  signal xytbgerw : boolean_vector(2 downto 3);
  signal lryxh : std_logic_vector(4 to 0);
  signal lezbwt : boolean_vector(2 downto 3);
  signal zhtm : std_logic_vector(4 to 0);
  signal upwslecx : std_logic;
begin
  tfqkireiv : entity work.ku
    port map (g => upwslecx, bksmfdn => zhtm, srw => lezbwt);
  dqjfenhg : entity work.ku
    port map (g => upwslecx, bksmfdn => lryxh, srw => xytbgerw);
  sz : entity work.ku
    port map (g => upwslecx, bksmfdn => zhtm, srw => rwowjkdr);
  yudxrkf : entity work.ku
    port map (g => ev, bksmfdn => y, srw => w);
  
  -- Multi-driven assignments
  ev <= upwslecx;
end kodrvigc;



-- Seed after: 12533249143924336394,2091696136730620127
