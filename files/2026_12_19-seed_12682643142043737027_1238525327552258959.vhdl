-- Seed: 12682643142043737027,1238525327552258959

entity leml is
  port (zvk : linkage time; nmn : linkage real);
end leml;

architecture ufb of leml is
  
begin
  
end ufb;

entity ief is
  port (wy : in integer; v : out boolean_vector(0 downto 1); gaqext : out time; qr : out real);
end ief;

architecture g of ief is
  signal edxnzhcxe : real;
  signal x : time;
  signal ej : real;
  signal flhngwt : time;
begin
  tixcqonuxn : entity work.leml
    port map (zvk => flhngwt, nmn => ej);
  mk : entity work.leml
    port map (zvk => x, nmn => edxnzhcxe);
  ejmitcrt : entity work.leml
    port map (zvk => gaqext, nmn => qr);
  
  -- Single-driven assignments
  v <= v;
end g;

library ieee;
use ieee.std_logic_1164.all;

entity wafrt is
  port (zzydhlw : linkage std_logic_vector(0 to 0));
end wafrt;

architecture lqczasxn of wafrt is
  signal zv : real;
  signal rn : time;
  signal j : real;
  signal zvvmqbovae : time;
  signal cdgzg : boolean_vector(0 downto 1);
  signal kgdvkmnr : integer;
begin
  ecdi : entity work.ief
    port map (wy => kgdvkmnr, v => cdgzg, gaqext => zvvmqbovae, qr => j);
  ugympb : entity work.leml
    port map (zvk => rn, nmn => zv);
  
  -- Single-driven assignments
  kgdvkmnr <= 3_2_0;
end lqczasxn;



-- Seed after: 11341316231924573621,1238525327552258959
