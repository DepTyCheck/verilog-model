-- Seed: 2030362587304001219,11309814752796497745

entity zrhwpxvxay is
  port (gdpqus : inout time; ednofj : out time; qyjzqpll : inout time);
end zrhwpxvxay;

architecture shbn of zrhwpxvxay is
  
begin
  -- Single-driven assignments
  ednofj <= qyjzqpll;
  gdpqus <= 16#B_A_7# us;
  qyjzqpll <= 8#0# ps;
end shbn;

library ieee;
use ieee.std_logic_1164.all;

entity zui is
  port (apujz : buffer std_logic; hnfh : linkage std_logic_vector(0 to 2); dyomggrkz : in std_logic);
end zui;

architecture gqkjmlhls of zui is
  signal tojwbjg : time;
  signal aazlhq : time;
  signal d : time;
  signal vnpobf : time;
  signal yty : time;
  signal sjiitd : time;
  signal zzoqm : time;
  signal mex : time;
  signal byffhppzf : time;
begin
  fxanowfg : entity work.zrhwpxvxay
    port map (gdpqus => byffhppzf, ednofj => mex, qyjzqpll => zzoqm);
  doy : entity work.zrhwpxvxay
    port map (gdpqus => sjiitd, ednofj => yty, qyjzqpll => vnpobf);
  hpm : entity work.zrhwpxvxay
    port map (gdpqus => d, ednofj => aazlhq, qyjzqpll => tojwbjg);
  
  -- Multi-driven assignments
  apujz <= 'L';
  apujz <= dyomggrkz;
end gqkjmlhls;



-- Seed after: 6499455856034085395,11309814752796497745
