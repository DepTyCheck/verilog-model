-- Seed: 15191334306443305781,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity jlqwvwlrt is
  port (dpqivntaqr : buffer std_logic_vector(3 downto 3));
end jlqwvwlrt;

architecture jcare of jlqwvwlrt is
  
begin
  -- Multi-driven assignments
  dpqivntaqr <= "0";
  dpqivntaqr <= "H";
  dpqivntaqr <= (others => 'Z');
  dpqivntaqr <= (others => 'X');
end jcare;

library ieee;
use ieee.std_logic_1164.all;

entity ywtgry is
  port (jmst : out std_logic_vector(0 downto 1); gbuj : in std_logic_vector(1 to 2));
end ywtgry;

library ieee;
use ieee.std_logic_1164.all;

architecture abgzuvyu of ywtgry is
  signal rq : std_logic_vector(3 downto 3);
begin
  wgu : entity work.jlqwvwlrt
    port map (dpqivntaqr => rq);
  
  -- Multi-driven assignments
  jmst <= "";
end abgzuvyu;

library ieee;
use ieee.std_logic_1164.all;

entity bagxam is
  port (v : out time_vector(4 downto 1); xu : buffer std_logic);
end bagxam;

library ieee;
use ieee.std_logic_1164.all;

architecture an of bagxam is
  signal rkedq : std_logic_vector(1 to 2);
  signal brxqqrvnz : std_logic_vector(0 downto 1);
  signal m : std_logic_vector(3 downto 3);
begin
  d : entity work.jlqwvwlrt
    port map (dpqivntaqr => m);
  anngrh : entity work.ywtgry
    port map (jmst => brxqqrvnz, gbuj => rkedq);
  
  -- Single-driven assignments
  v <= v;
  
  -- Multi-driven assignments
  xu <= 'U';
  xu <= xu;
  xu <= 'W';
  rkedq <= ('X', '-');
end an;



-- Seed after: 13220812782423418899,7483803100266808925
