module Render.JsonResume (
  jsonResume,
) where

import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson.Key as Key
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Types.Compose
import Types.Core

-- A resume in the JSON Resume schema (jsonresume.org, schema 1.0.0), for
-- the tools that read it. The mapping:
--
--   Employment      work
--   Volunteer       volunteer
--   Education       education
--   Award           awards
--   Certification   certificates
--   Publication     publications
--   Project         projects
--   Credit          projects, with the organisation as the entity
--   Summary         basics.summary, the first one's description
--   SkillGroup      skills, the title as the name, bullets as keywords
--   a skills line   skills, the group as the name, skills as keywords
--   a reference     references
--
-- The schema has no place for a cover letter's paragraphs or for the lists
-- printed under an entry, so those are left out. A contact line labelled
-- email, phone or website (in any case) fills the field of that name;
-- every other contact line becomes a profile, with the label as the
-- network.
jsonResume :: ResolvedDocument -> Value
jsonResume document =
  object
    [ "$schema" .= ("https://raw.githubusercontent.com/jsonresume/resume-schema/v1.0.0/schema.json" :: Text)
    , "basics" .= basics
    , "work" .= [work e | e <- ofKind Employment]
    , "volunteer" .= [volunteer e | e <- ofKind Volunteer]
    , "education" .= [education e | e <- ofKind Education]
    , "awards" .= [award e | e <- ofKind Award]
    , "certificates" .= [certificate e | e <- ofKind Certification]
    , "publications" .= [publication e | e <- ofKind Publication]
    , "skills" .= (skillGroups <> skillLines)
    , "projects" .= [project e | e <- ofKind Project <> ofKind Credit]
    , "references" .= references
    ]
  where
    identity = rdIdentity document
    entries = [e | s <- rdSections document, EntriesBody es <- [rsBody s], e <- es]
    ofKind kind = filter ((== kind) . reKind) entries

    contact name =
      case [contactValue c | c <- identityContacts identity, T.toLower (T.strip (contactLabel c)) `elem` name] of
        (value : _) -> Just value
        [] -> Nothing
    known = ["email", "e-mail", "phone", "telephone", "mobile", "website", "url", "web"]

    basics =
      fields
        [ "name" .=? Just (identityName identity)
        , "email" .=? contact ["email", "e-mail"]
        , "phone" .=? contact ["phone", "telephone", "mobile"]
        , "url" .=? contact ["website", "url", "web"]
        , "summary" .=? summary
        , location
        , Just
            ( "profiles"
                .= [ object ["network" .= contactLabel c, "url" .= contactValue c]
                   | c <- identityContacts identity
                   , T.toLower (T.strip (contactLabel c)) `notElem` known
                   ]
            )
        ]

    -- The address as the document prints it, which respects how much of
    -- it the user chose to show.
    location = case fromMaybe [] (rdAddress document) of
      [] -> Nothing
      ls -> Just ("location" .= object ["address" .= T.intercalate ", " ls])

    summary = case ofKind Summary of
      (e : _) -> description e
      [] -> Nothing

    description e = resolvedText <$> reDescription e
    highlights e = map (resolvedText . rbText) (reBullets e)

    startDate e = case reDates e of
      Dated start _ -> Just (iso start)
      Undated -> Nothing
    endDate e = case reDates e of
      Dated _ (Until finish) -> Just (iso finish)
      _ -> Nothing

    -- JSON Resume dates are ISO 8601 to the precision known: "2020-03" or
    -- "2014".
    iso ym = T.pack (show (ymYear ym)) <> maybe "" (\m -> "-" <> T.justifyRight 2 '0' (T.pack (show m))) (ymMonth ym)

    work e =
      fields
        [ "name" .=? reOrganisation e
        , "position" .=? Just (reTitle e)
        , "location" .=? reLocation e
        , "url" .=? reUrl e
        , "startDate" .=? startDate e
        , "endDate" .=? endDate e
        , "summary" .=? description e
        , Just ("highlights" .= highlights e)
        ]

    volunteer e =
      fields
        [ "organization" .=? reOrganisation e
        , "position" .=? Just (reTitle e)
        , "url" .=? reUrl e
        , "startDate" .=? startDate e
        , "endDate" .=? endDate e
        , "summary" .=? description e
        , Just ("highlights" .= highlights e)
        ]

    education e =
      fields
        [ "institution" .=? reOrganisation e
        , "area" .=? Just (reTitle e)
        , "url" .=? reUrl e
        , "startDate" .=? startDate e
        , "endDate" .=? endDate e
        , Just ("courses" .= highlights e)
        ]

    award e =
      fields
        [ "title" .=? Just (reTitle e)
        , "awarder" .=? reOrganisation e
        , "date" .=? startDate e
        , "summary" .=? description e
        ]

    certificate e =
      fields
        [ "name" .=? Just (reTitle e)
        , "issuer" .=? reOrganisation e
        , "date" .=? startDate e
        , "url" .=? reUrl e
        ]

    publication e =
      fields
        [ "name" .=? Just (reTitle e)
        , "publisher" .=? reOrganisation e
        , "releaseDate" .=? startDate e
        , "url" .=? reUrl e
        , "summary" .=? description e
        ]

    project e =
      fields
        [ "name" .=? Just (reTitle e)
        , "entity" .=? reOrganisation e
        , "url" .=? reUrl e
        , "startDate" .=? startDate e
        , "endDate" .=? endDate e
        , "description" .=? description e
        , Just ("highlights" .= highlights e)
        ]

    skillGroups =
      [ object ["name" .= reTitle e, "keywords" .= highlights e]
      | e <- ofKind SkillGroup
      ]

    skillLines =
      [ object ["name" .= fromMaybe "Skills" (slGroup l), "keywords" .= map skName (slSkills l)]
      | s <- rdSections document
      , SkillsBody ls <- [rsBody s]
      , l <- ls
      ]

    references =
      [ object
        [ "name" .= refName r
        , "reference"
            .= T.intercalate
              ". "
              (catMaybes [nonEmpty (T.intercalate ", " (catMaybes [refTitle r, refOrganisation r])), nonEmpty (refRelationship r)])
        ]
      | s <- rdSections document
      , ReferencesBody rs <- [rsBody s]
      , r <- rs
      ]

    nonEmpty t = if T.null (T.strip t) then Nothing else Just t

    fields = object . catMaybes
    name .=? value = (Key.fromText name .=) <$> (value :: Maybe Text)
