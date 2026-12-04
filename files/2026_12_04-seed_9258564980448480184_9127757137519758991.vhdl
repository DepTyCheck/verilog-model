-- Seed: 9258564980448480184,9127757137519758991

entity qkvrotzt is
  port (xxrlwaxpw : out integer_vector(0 downto 3); yzzingnwza : in integer; wp : in bit; qveyljzqav : linkage boolean_vector(1 downto 3));
end qkvrotzt;

architecture yfaatyv of qkvrotzt is
  
begin
  -- Single-driven assignments
  xxrlwaxpw <= (others => 0);
end yfaatyv;

library ieee;
use ieee.std_logic_1164.all;

entity ewl is
  port (k : linkage std_logic_vector(0 to 4); silrf : inout integer);
end ewl;

architecture duxws of ewl is
  signal xuozymo : boolean_vector(1 downto 3);
  signal iu : integer;
  signal gn : integer_vector(0 downto 3);
  signal uqyzu : boolean_vector(1 downto 3);
  signal ow : bit;
  signal yegkv : integer;
  signal pimctjkktb : integer_vector(0 downto 3);
  signal ebbkupljr : boolean_vector(1 downto 3);
  signal v : bit;
  signal y : integer_vector(0 downto 3);
begin
  yuuzvgrke : entity work.qkvrotzt
    port map (xxrlwaxpw => y, yzzingnwza => silrf, wp => v, qveyljzqav => ebbkupljr);
  gogfe : entity work.qkvrotzt
    port map (xxrlwaxpw => pimctjkktb, yzzingnwza => yegkv, wp => ow, qveyljzqav => uqyzu);
  banw : entity work.qkvrotzt
    port map (xxrlwaxpw => gn, yzzingnwza => iu, wp => v, qveyljzqav => xuozymo);
  
  -- Single-driven assignments
  silrf <= yegkv;
  yegkv <= 2_1_1;
  v <= '0';
end duxws;



-- Seed after: 12829448242748469445,9127757137519758991
