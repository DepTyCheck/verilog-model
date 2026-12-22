-- Seed: 2391390570236821050,413211961850910359

entity yi is
  port (hajeoflge : inout string(2 downto 4));
end yi;

architecture ecmmwk of yi is
  
begin
  -- Single-driven assignments
  hajeoflge <= hajeoflge;
end ecmmwk;

entity nogi is
  port (tdasvt : inout time; aunbvhlhr : inout time_vector(0 downto 0); ois : out time);
end nogi;

architecture wfn of nogi is
  signal vl : string(2 downto 4);
  signal bjgxskait : string(2 downto 4);
begin
  boh : entity work.yi
    port map (hajeoflge => bjgxskait);
  suewalqk : entity work.yi
    port map (hajeoflge => vl);
  
  -- Single-driven assignments
  ois <= ois;
  tdasvt <= 3_0_2_4.1 ps;
  aunbvhlhr <= aunbvhlhr;
end wfn;



-- Seed after: 15626830430966143794,413211961850910359
