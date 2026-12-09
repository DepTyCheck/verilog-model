-- Seed: 15364662995088758138,9418493097342925883

entity bclgfejja is
  port (zhdqhod : inout time);
end bclgfejja;

architecture tdzfcz of bclgfejja is
  
begin
  -- Single-driven assignments
  zhdqhod <= zhdqhod;
end tdzfcz;

library ieee;
use ieee.std_logic_1164.all;

entity xbmftawlc is
  port (eejf : in character; dvskjd : inout std_logic_vector(3 to 3); osof : out time; ehgsc : in std_logic_vector(3 downto 1));
end xbmftawlc;

architecture msx of xbmftawlc is
  signal tz : time;
  signal wrbd : time;
begin
  wokbfenu : entity work.bclgfejja
    port map (zhdqhod => wrbd);
  cv : entity work.bclgfejja
    port map (zhdqhod => tz);
  dpjnhpb : entity work.bclgfejja
    port map (zhdqhod => osof);
  
  -- Multi-driven assignments
  dvskjd <= "W";
  dvskjd <= (others => '0');
end msx;



-- Seed after: 16886636812101022958,9418493097342925883
