-- Seed: 10416910127520571806,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity myz is
  port (a : inout std_logic_vector(4 to 3); azzwdanpns : in bit; lyfuyfnbl : inout integer);
end myz;

architecture df of myz is
  
begin
  -- Single-driven assignments
  lyfuyfnbl <= 16#F_6_5#;
  
  -- Multi-driven assignments
  a <= (others => '0');
  a <= a;
  a <= a;
  a <= (others => '0');
end df;

library ieee;
use ieee.std_logic_1164.all;

entity gijag is
  port (j : out std_logic; wkoolcwhqu : in time_vector(1 to 1); ncfaig : inout std_logic_vector(0 to 0); vfdi : linkage time_vector(2 downto 2));
end gijag;

library ieee;
use ieee.std_logic_1164.all;

architecture tnztxjl of gijag is
  signal z : integer;
  signal absfbrqw : bit;
  signal hdtyqaxffh : integer;
  signal eyjxvgv : std_logic_vector(4 to 3);
  signal oyplaqhmf : integer;
  signal mzdysc : bit;
  signal ravajin : std_logic_vector(4 to 3);
begin
  aafmeyg : entity work.myz
    port map (a => ravajin, azzwdanpns => mzdysc, lyfuyfnbl => oyplaqhmf);
  itzelbist : entity work.myz
    port map (a => eyjxvgv, azzwdanpns => mzdysc, lyfuyfnbl => hdtyqaxffh);
  eisjqgj : entity work.myz
    port map (a => ravajin, azzwdanpns => absfbrqw, lyfuyfnbl => z);
  
  -- Single-driven assignments
  mzdysc <= '0';
  absfbrqw <= mzdysc;
  
  -- Multi-driven assignments
  eyjxvgv <= ravajin;
  ncfaig <= ncfaig;
  eyjxvgv <= ravajin;
  ncfaig <= ncfaig;
end tnztxjl;



-- Seed after: 5391708262944966105,17111002878717095789
