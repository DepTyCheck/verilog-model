-- Seed: 1119317931474299424,2367547912866441307

entity ktye is
  port (oru : buffer bit_vector(0 downto 3));
end ktye;

architecture xr of ktye is
  
begin
  -- Single-driven assignments
  oru <= (others => '0');
end xr;

entity uoyk is
  port (ofnnf : linkage real);
end uoyk;

architecture ppglx of uoyk is
  signal m : bit_vector(0 downto 3);
  signal jyvxxabolb : bit_vector(0 downto 3);
begin
  cwsvyboid : entity work.ktye
    port map (oru => jyvxxabolb);
  fjkjsbzc : entity work.ktye
    port map (oru => m);
end ppglx;

entity pagorgrbu is
  port (go : in time);
end pagorgrbu;

architecture nnwk of pagorgrbu is
  signal fylhge : real;
  signal csicsfr : bit_vector(0 downto 3);
  signal gpc : real;
begin
  ts : entity work.uoyk
    port map (ofnnf => gpc);
  e : entity work.ktye
    port map (oru => csicsfr);
  jltqqos : entity work.uoyk
    port map (ofnnf => fylhge);
end nnwk;



-- Seed after: 11937032783914279439,2367547912866441307
