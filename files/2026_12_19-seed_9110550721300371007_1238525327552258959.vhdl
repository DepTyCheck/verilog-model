-- Seed: 9110550721300371007,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity uyaxnndkqz is
  port (fywcmqvl : linkage std_logic_vector(1 downto 0); nonwi : in time; eoulp : inout boolean);
end uyaxnndkqz;

architecture rc of uyaxnndkqz is
  
begin
  
end rc;

entity porxtuomm is
  port (ypluzxgyzb : inout boolean);
end porxtuomm;

library ieee;
use ieee.std_logic_1164.all;

architecture onvdm of porxtuomm is
  signal mtgsacj : time;
  signal tucyeqh : std_logic_vector(1 downto 0);
  signal kjakrgt : boolean;
  signal loq : boolean;
  signal fmpnk : time;
  signal v : std_logic_vector(1 downto 0);
begin
  ubtqqcs : entity work.uyaxnndkqz
    port map (fywcmqvl => v, nonwi => fmpnk, eoulp => loq);
  d : entity work.uyaxnndkqz
    port map (fywcmqvl => v, nonwi => fmpnk, eoulp => kjakrgt);
  lmk : entity work.uyaxnndkqz
    port map (fywcmqvl => tucyeqh, nonwi => mtgsacj, eoulp => ypluzxgyzb);
  
  -- Single-driven assignments
  mtgsacj <= 16#9_E_3# fs;
  fmpnk <= 3304 ms;
  
  -- Multi-driven assignments
  v <= "1-";
  v <= "--";
  tucyeqh <= v;
  tucyeqh <= ('H', '-');
end onvdm;

entity q is
  port (uf : buffer severity_level; grcachsb : buffer real);
end q;

library ieee;
use ieee.std_logic_1164.all;

architecture wegfsozsnn of q is
  signal ceq : boolean;
  signal vkgiyw : std_logic_vector(1 downto 0);
  signal bnfywupuhp : boolean;
  signal imthzttmwi : time;
  signal ryb : std_logic_vector(1 downto 0);
  signal rijmkwp : boolean;
  signal wracfo : time;
  signal sfzzdrg : std_logic_vector(1 downto 0);
  signal lpejzb : boolean;
begin
  ouhrbdxkld : entity work.porxtuomm
    port map (ypluzxgyzb => lpejzb);
  gwvui : entity work.uyaxnndkqz
    port map (fywcmqvl => sfzzdrg, nonwi => wracfo, eoulp => rijmkwp);
  syfjtlymoj : entity work.uyaxnndkqz
    port map (fywcmqvl => ryb, nonwi => imthzttmwi, eoulp => bnfywupuhp);
  latzwnnwdk : entity work.uyaxnndkqz
    port map (fywcmqvl => vkgiyw, nonwi => wracfo, eoulp => ceq);
  
  -- Single-driven assignments
  wracfo <= wracfo;
  uf <= uf;
end wegfsozsnn;



-- Seed after: 4009693769796926113,1238525327552258959
