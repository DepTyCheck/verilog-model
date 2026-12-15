-- Seed: 3306349385760630664,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity zloscnidpc is
  port (wbwmlbncsh : linkage std_logic; kzysl : buffer severity_level);
end zloscnidpc;

architecture d of zloscnidpc is
  
begin
  
end d;

entity zcudamumes is
  port (hunbfhkld : linkage integer);
end zcudamumes;

library ieee;
use ieee.std_logic_1164.all;

architecture sgymlty of zcudamumes is
  signal aatxqto : severity_level;
  signal hbj : severity_level;
  signal ugmlov : severity_level;
  signal ypcb : severity_level;
  signal ylgethd : std_logic;
begin
  s : entity work.zloscnidpc
    port map (wbwmlbncsh => ylgethd, kzysl => ypcb);
  wyvaipkrrr : entity work.zloscnidpc
    port map (wbwmlbncsh => ylgethd, kzysl => ugmlov);
  lynbazyxcg : entity work.zloscnidpc
    port map (wbwmlbncsh => ylgethd, kzysl => hbj);
  doxlpvbd : entity work.zloscnidpc
    port map (wbwmlbncsh => ylgethd, kzysl => aatxqto);
  
  -- Multi-driven assignments
  ylgethd <= ylgethd;
  ylgethd <= ylgethd;
  ylgethd <= 'W';
end sgymlty;

entity wr is
  port (ozepavv : inout boolean_vector(0 to 1));
end wr;

library ieee;
use ieee.std_logic_1164.all;

architecture umd of wr is
  signal sxxdodenf : severity_level;
  signal rhwxuprzoc : std_logic;
begin
  hjjplb : entity work.zloscnidpc
    port map (wbwmlbncsh => rhwxuprzoc, kzysl => sxxdodenf);
  
  -- Single-driven assignments
  ozepavv <= ozepavv;
  
  -- Multi-driven assignments
  rhwxuprzoc <= rhwxuprzoc;
  rhwxuprzoc <= 'L';
  rhwxuprzoc <= rhwxuprzoc;
end umd;

entity um is
  port (nkuviz : in real_vector(0 to 2); onoskhf : buffer severity_level);
end um;

architecture mphb of um is
  signal pihebwn : boolean_vector(0 to 1);
  signal hsybg : integer;
begin
  pzzch : entity work.zcudamumes
    port map (hunbfhkld => hsybg);
  quly : entity work.wr
    port map (ozepavv => pihebwn);
end mphb;



-- Seed after: 908131556187035442,5055548114047852695
