-- Seed: 9326597770182255829,11247572906553390835

entity ehfuwppelp is
  port (xhlqoqdxt : inout time_vector(1 downto 2); eeqrdh : linkage real; cyvl : in time);
end ehfuwppelp;

architecture hhzjk of ehfuwppelp is
  
begin
  -- Single-driven assignments
  xhlqoqdxt <= (others => 0 ns);
end hhzjk;

library ieee;
use ieee.std_logic_1164.all;

entity cwhk is
  port (vrgvu : out integer; zzsujx : out std_logic_vector(4 downto 2); rwkeyjc : out severity_level);
end cwhk;

architecture eoispilzc of cwhk is
  signal rbbia : time;
  signal qfdiypz : real;
  signal rnvpx : time_vector(1 downto 2);
  signal vihf : real;
  signal hfod : time_vector(1 downto 2);
  signal kjnlu : time;
  signal haq : real;
  signal yfpwkb : time_vector(1 downto 2);
begin
  gsim : entity work.ehfuwppelp
    port map (xhlqoqdxt => yfpwkb, eeqrdh => haq, cyvl => kjnlu);
  hy : entity work.ehfuwppelp
    port map (xhlqoqdxt => hfod, eeqrdh => vihf, cyvl => kjnlu);
  pba : entity work.ehfuwppelp
    port map (xhlqoqdxt => rnvpx, eeqrdh => qfdiypz, cyvl => rbbia);
  
  -- Single-driven assignments
  kjnlu <= kjnlu;
  rwkeyjc <= WARNING;
  
  -- Multi-driven assignments
  zzsujx <= zzsujx;
  zzsujx <= "0UX";
  zzsujx <= "W-0";
  zzsujx <= ('U', 'Z', '0');
end eoispilzc;



-- Seed after: 14998412818657798146,11247572906553390835
