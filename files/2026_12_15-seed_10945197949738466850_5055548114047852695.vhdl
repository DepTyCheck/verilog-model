-- Seed: 10945197949738466850,5055548114047852695

entity zuqkja is
  port (oukjpms : inout boolean_vector(3 to 1); uoljbn : linkage integer_vector(1 downto 3));
end zuqkja;

architecture h of zuqkja is
  
begin
  -- Single-driven assignments
  oukjpms <= (others => TRUE);
end h;

entity mluhebjg is
  port (bmcbmjwq : in character);
end mluhebjg;

architecture yfabfh of mluhebjg is
  
begin
  
end yfabfh;

library ieee;
use ieee.std_logic_1164.all;

entity olwrycs is
  port (s : buffer std_logic_vector(1 downto 4); a : out boolean_vector(4 to 1); qqfjanxjm : linkage time);
end olwrycs;

architecture ygwajfv of olwrycs is
  signal wkqgwnu : integer_vector(1 downto 3);
  signal wbf : integer_vector(1 downto 3);
  signal ejfzybezca : boolean_vector(3 to 1);
begin
  vekmjvoy : entity work.zuqkja
    port map (oukjpms => ejfzybezca, uoljbn => wbf);
  ccsjlfqj : entity work.zuqkja
    port map (oukjpms => a, uoljbn => wkqgwnu);
end ygwajfv;



-- Seed after: 7412773684342227771,5055548114047852695
