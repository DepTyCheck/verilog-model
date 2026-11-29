-- Seed: 6270513863231490018,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity uv is
  port (xdra : out std_logic; s : in integer; bvghdk : buffer real; tfb : in time);
end uv;

architecture qdx of uv is
  
begin
  -- Single-driven assignments
  bvghdk <= 242.4;
end qdx;

entity hegznma is
  port (tm : inout time; xcqivjxu : linkage integer; olk : inout bit_vector(2 downto 1); imlj : out time);
end hegznma;

library ieee;
use ieee.std_logic_1164.all;

architecture ixpndwyhoh of hegznma is
  signal cxttk : real;
  signal plap : integer;
  signal wsbmmu : std_logic;
  signal y : time;
  signal dr : real;
  signal bwcuyvkhl : integer;
  signal qy : std_logic;
  signal fongdsgauz : time;
  signal iclv : real;
  signal xodkfxoocb : real;
  signal iqgnzx : integer;
  signal inxemomrk : std_logic;
begin
  tcfjknzrvn : entity work.uv
    port map (xdra => inxemomrk, s => iqgnzx, bvghdk => xodkfxoocb, tfb => tm);
  cwvp : entity work.uv
    port map (xdra => inxemomrk, s => iqgnzx, bvghdk => iclv, tfb => fongdsgauz);
  ppepvjed : entity work.uv
    port map (xdra => qy, s => bwcuyvkhl, bvghdk => dr, tfb => y);
  fiw : entity work.uv
    port map (xdra => wsbmmu, s => plap, bvghdk => cxttk, tfb => imlj);
  
  -- Multi-driven assignments
  inxemomrk <= 'X';
  inxemomrk <= wsbmmu;
  inxemomrk <= '-';
end ixpndwyhoh;



-- Seed after: 14728898210365798921,13336116871805595947
