-- Seed: 16970958383227841117,4264563900916752515

entity fkjfudmcs is
  port (wm : buffer character; dgxjw : linkage string(2 downto 3));
end fkjfudmcs;

architecture bd of fkjfudmcs is
  
begin
  -- Single-driven assignments
  wm <= 'q';
end bd;

entity y is
  port (mivdzdxxj : in time; o : inout character);
end y;

architecture zfj of y is
  signal zfmhhmx : string(2 downto 3);
  signal cwtjshjav : string(2 downto 3);
  signal gm : character;
  signal tnf : string(2 downto 3);
  signal dllxkoczti : character;
begin
  nkgqrdae : entity work.fkjfudmcs
    port map (wm => dllxkoczti, dgxjw => tnf);
  aaspr : entity work.fkjfudmcs
    port map (wm => gm, dgxjw => cwtjshjav);
  esuptnt : entity work.fkjfudmcs
    port map (wm => o, dgxjw => zfmhhmx);
end zfj;



-- Seed after: 4737460056375048016,4264563900916752515
