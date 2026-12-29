-- Seed: 766721324854074486,12666732293717370003

library ieee;
use ieee.std_logic_1164.all;

entity yt is
  port (okqafwrt : inout std_logic; lo : buffer boolean_vector(1 to 2));
end yt;

architecture scqo of yt is
  
begin
  -- Single-driven assignments
  lo <= lo;
  
  -- Multi-driven assignments
  okqafwrt <= okqafwrt;
  okqafwrt <= 'U';
  okqafwrt <= 'H';
  okqafwrt <= okqafwrt;
end scqo;

library ieee;
use ieee.std_logic_1164.all;

entity rupjyj is
  port (hivrqgfek : in time; xcvlx : linkage std_logic_vector(3 downto 1); fahmzug : buffer std_logic; mamnhlpcc : out std_logic);
end rupjyj;

library ieee;
use ieee.std_logic_1164.all;

architecture cjpc of rupjyj is
  signal jnrxevaqqc : boolean_vector(1 to 2);
  signal rwkodx : boolean_vector(1 to 2);
  signal mbabkcca : std_logic;
  signal qkdmp : boolean_vector(1 to 2);
  signal wqpj : std_logic;
  signal oygtlzjek : boolean_vector(1 to 2);
begin
  pwass : entity work.yt
    port map (okqafwrt => mamnhlpcc, lo => oygtlzjek);
  rxzur : entity work.yt
    port map (okqafwrt => wqpj, lo => qkdmp);
  ojpaxwjyv : entity work.yt
    port map (okqafwrt => mbabkcca, lo => rwkodx);
  zccz : entity work.yt
    port map (okqafwrt => wqpj, lo => jnrxevaqqc);
  
  -- Multi-driven assignments
  mamnhlpcc <= '0';
end cjpc;



-- Seed after: 3710899983811415143,12666732293717370003
