-- Seed: 17949114116185254345,14388069477362555709

entity lviatmmqf is
  port (o : buffer severity_level; rl : in bit; ubvhw : in boolean_vector(1 downto 3); wcjwmdftdv : in integer);
end lviatmmqf;

architecture xgwxjzbmd of lviatmmqf is
  
begin
  -- Single-driven assignments
  o <= o;
end xgwxjzbmd;

library ieee;
use ieee.std_logic_1164.all;

entity chd is
  port (q : linkage std_logic);
end chd;

architecture phtvn of chd is
  signal rbxbqpset : bit;
  signal mkziuk : severity_level;
  signal r : boolean_vector(1 downto 3);
  signal ium : severity_level;
  signal koy : integer;
  signal trh : boolean_vector(1 downto 3);
  signal qy : bit;
  signal kpizwf : severity_level;
begin
  uq : entity work.lviatmmqf
    port map (o => kpizwf, rl => qy, ubvhw => trh, wcjwmdftdv => koy);
  o : entity work.lviatmmqf
    port map (o => ium, rl => qy, ubvhw => r, wcjwmdftdv => koy);
  vuoyt : entity work.lviatmmqf
    port map (o => mkziuk, rl => rbxbqpset, ubvhw => trh, wcjwmdftdv => koy);
  
  -- Single-driven assignments
  qy <= '1';
  trh <= (others => TRUE);
end phtvn;

entity t is
  port (bolrpdvkq : out severity_level; xr : in boolean; qic : buffer bit);
end t;

architecture ovxsfhcti of t is
  signal kzwlbuku : boolean_vector(1 downto 3);
  signal onsgprzx : bit;
  signal geuvl : boolean_vector(1 downto 3);
  signal ursw : severity_level;
  signal tngsa : integer;
  signal fxzay : severity_level;
  signal wujvjqh : integer;
  signal cndttx : boolean_vector(1 downto 3);
  signal eueinhm : severity_level;
begin
  wpp : entity work.lviatmmqf
    port map (o => eueinhm, rl => qic, ubvhw => cndttx, wcjwmdftdv => wujvjqh);
  sp : entity work.lviatmmqf
    port map (o => fxzay, rl => qic, ubvhw => cndttx, wcjwmdftdv => tngsa);
  pihfsho : entity work.lviatmmqf
    port map (o => ursw, rl => qic, ubvhw => geuvl, wcjwmdftdv => tngsa);
  rvymp : entity work.lviatmmqf
    port map (o => bolrpdvkq, rl => onsgprzx, ubvhw => kzwlbuku, wcjwmdftdv => wujvjqh);
  
  -- Single-driven assignments
  qic <= '1';
  onsgprzx <= '0';
end ovxsfhcti;

entity jcyxnwo is
  port (bc : buffer real; i : in time);
end jcyxnwo;

library ieee;
use ieee.std_logic_1164.all;

architecture mxbjkyjqtm of jcyxnwo is
  signal kmebec : integer;
  signal gcqhb : boolean_vector(1 downto 3);
  signal paerp : bit;
  signal ubbwhplkaz : severity_level;
  signal meex : std_logic;
begin
  hhdu : entity work.chd
    port map (q => meex);
  hbotxfp : entity work.lviatmmqf
    port map (o => ubbwhplkaz, rl => paerp, ubvhw => gcqhb, wcjwmdftdv => kmebec);
  
  -- Single-driven assignments
  paerp <= paerp;
end mxbjkyjqtm;



-- Seed after: 10673181758395568628,14388069477362555709
