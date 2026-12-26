-- Seed: 14541537263451093604,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity mwlcbmeuti is
  port (sozvkjef : in integer_vector(0 downto 4); ajrjete : inout time; jfgl : inout std_logic);
end mwlcbmeuti;

architecture xwoe of mwlcbmeuti is
  
begin
  -- Single-driven assignments
  ajrjete <= 3_0 ns;
  
  -- Multi-driven assignments
  jfgl <= 'H';
  jfgl <= '-';
end xwoe;

entity opxwlvauh is
  port (xtncfmigwn : buffer integer; kb : inout bit; segjahjuhc : out time);
end opxwlvauh;

library ieee;
use ieee.std_logic_1164.all;

architecture zpaklghrc of opxwlvauh is
  signal we : std_logic;
  signal jrxtlusea : integer_vector(0 downto 4);
begin
  o : entity work.mwlcbmeuti
    port map (sozvkjef => jrxtlusea, ajrjete => segjahjuhc, jfgl => we);
  
  -- Single-driven assignments
  kb <= '0';
  jrxtlusea <= (others => 0);
end zpaklghrc;



-- Seed after: 887693250905823921,4483133019030050441
