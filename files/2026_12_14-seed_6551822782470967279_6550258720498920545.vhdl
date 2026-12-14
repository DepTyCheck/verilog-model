-- Seed: 6551822782470967279,6550258720498920545

entity kaangjot is
  port (hvms : in integer; dpacizqt : inout real_vector(1 downto 3));
end kaangjot;

architecture fmn of kaangjot is
  
begin
  -- Single-driven assignments
  dpacizqt <= (others => 0.0);
end fmn;

library ieee;
use ieee.std_logic_1164.all;

entity xurgnlt is
  port (qkz : out std_logic; umgncdd : buffer std_logic);
end xurgnlt;

architecture f of xurgnlt is
  signal exu : real_vector(1 downto 3);
  signal eyvyqoroof : integer;
  signal yazzuxuwf : real_vector(1 downto 3);
  signal scj : integer;
  signal npvsc : real_vector(1 downto 3);
  signal snqtjzsmrh : integer;
begin
  crivfngzi : entity work.kaangjot
    port map (hvms => snqtjzsmrh, dpacizqt => npvsc);
  tudm : entity work.kaangjot
    port map (hvms => scj, dpacizqt => yazzuxuwf);
  qtzgvhz : entity work.kaangjot
    port map (hvms => eyvyqoroof, dpacizqt => exu);
  
  -- Single-driven assignments
  snqtjzsmrh <= snqtjzsmrh;
  scj <= snqtjzsmrh;
end f;

entity zpv is
  port (sznuc : in integer_vector(1 downto 1); tphbo : out real; j : inout integer; kgjtso : out integer);
end zpv;

architecture hmdg of zpv is
  signal o : real_vector(1 downto 3);
  signal wgzehun : integer;
begin
  i : entity work.kaangjot
    port map (hvms => wgzehun, dpacizqt => o);
end hmdg;



-- Seed after: 16637860482227758292,6550258720498920545
