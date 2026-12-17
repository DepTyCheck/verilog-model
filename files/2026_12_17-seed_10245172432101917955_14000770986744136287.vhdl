-- Seed: 10245172432101917955,14000770986744136287

entity ho is
  port (vsjwpvord : linkage severity_level; lmxvu : buffer string(3 downto 4));
end ho;

architecture x of ho is
  
begin
  
end x;

library ieee;
use ieee.std_logic_1164.all;

entity r is
  port (eisbit : inout time; pgalmvrno : in std_logic_vector(1 to 2); mfrezuf : out integer);
end r;

architecture fnexld of r is
  signal hnb : string(3 downto 4);
  signal vo : severity_level;
  signal ktvdef : string(3 downto 4);
  signal gxukvsakgj : severity_level;
  signal hug : string(3 downto 4);
  signal qfopneb : severity_level;
  signal kmxus : string(3 downto 4);
  signal o : severity_level;
begin
  tpxrnka : entity work.ho
    port map (vsjwpvord => o, lmxvu => kmxus);
  zjosjzia : entity work.ho
    port map (vsjwpvord => qfopneb, lmxvu => hug);
  ubk : entity work.ho
    port map (vsjwpvord => gxukvsakgj, lmxvu => ktvdef);
  jaz : entity work.ho
    port map (vsjwpvord => vo, lmxvu => hnb);
  
  -- Single-driven assignments
  eisbit <= eisbit;
end fnexld;



-- Seed after: 12436098846421620151,14000770986744136287
