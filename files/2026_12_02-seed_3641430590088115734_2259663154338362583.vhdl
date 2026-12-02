-- Seed: 3641430590088115734,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity hcvgv is
  port (zpxjlrfbw : linkage time; h : in time; qjxhnad : out std_logic_vector(3 to 3); ztkjqzqsw : out std_logic);
end hcvgv;

architecture uymcq of hcvgv is
  
begin
  
end uymcq;

entity o is
  port (arz : out integer; kuhjn : in time_vector(4 downto 2); f : in boolean_vector(0 to 4));
end o;

architecture enmprdyov of o is
  
begin
  -- Single-driven assignments
  arz <= arz;
end enmprdyov;

library ieee;
use ieee.std_logic_1164.all;

entity xq is
  port (fiuse : linkage time; psngburrli : buffer integer; tvkexcg : linkage integer; trwybs : out std_logic_vector(2 to 1));
end xq;

library ieee;
use ieee.std_logic_1164.all;

architecture li of xq is
  signal mio : boolean_vector(0 to 4);
  signal kveqrywvwg : time_vector(4 downto 2);
  signal wnhsu : std_logic;
  signal bhjvhlexi : std_logic_vector(3 to 3);
  signal rgikrhhxzk : time;
  signal wnhb : std_logic;
  signal licjpmugox : std_logic_vector(3 to 3);
  signal wvzsfrva : time;
  signal hjiqbccw : time;
  signal vdcmydriid : std_logic;
  signal sdjjexm : std_logic_vector(3 to 3);
  signal pk : time;
  signal scowczr : time;
begin
  gqn : entity work.hcvgv
    port map (zpxjlrfbw => scowczr, h => pk, qjxhnad => sdjjexm, ztkjqzqsw => vdcmydriid);
  oakd : entity work.hcvgv
    port map (zpxjlrfbw => hjiqbccw, h => wvzsfrva, qjxhnad => licjpmugox, ztkjqzqsw => wnhb);
  rff : entity work.hcvgv
    port map (zpxjlrfbw => fiuse, h => rgikrhhxzk, qjxhnad => bhjvhlexi, ztkjqzqsw => wnhsu);
  seg : entity work.o
    port map (arz => psngburrli, kuhjn => kveqrywvwg, f => mio);
  
  -- Single-driven assignments
  pk <= 16#8_D_A_3.B_E# fs;
  rgikrhhxzk <= scowczr;
  kveqrywvwg <= (2_4_1 ns, 2 min, 2#1_1_0_1_0# fs);
  mio <= (FALSE, TRUE, TRUE, TRUE, FALSE);
  wvzsfrva <= hjiqbccw;
  
  -- Multi-driven assignments
  licjpmugox <= sdjjexm;
  wnhb <= vdcmydriid;
  wnhsu <= vdcmydriid;
end li;



-- Seed after: 2097384541365696053,2259663154338362583
