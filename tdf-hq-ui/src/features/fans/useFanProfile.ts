import { useEffect, useMemo, useRef } from 'react';
import { useOwnedProfileDraft } from './useOwnedProfileDraft';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Fans } from '../../api/fans';
import type { FanProfileDTO, FanProfileUpdate } from '../../api/types';

const emptyFanProfileDraft: FanProfileUpdate = {
  fpuDisplayName: '',
  fpuBio: '',
  fpuCity: '',
  fpuFavoriteGenreIds: [],
  fpuAvatarUrl: '',
};

export function useFanProfile({
  enabled,
  viewerId,
  onProfileSaved,
}: {
  enabled: boolean;
  viewerId: number | null;
  onProfileSaved?: (profile: FanProfileUpdate) => void;
}) {
  const qc = useQueryClient();
  const profileQuery = useQuery({
    queryKey: ['fan-profile', viewerId],
    queryFn: Fans.getProfile,
    enabled,
  });
  const baseline = useMemo(() => {
    const profile = profileQuery.data;
    if (!enabled || !profileQuery.isSuccess || profile?.fpArtistId !== viewerId) return undefined;
    return {
      fpuDisplayName: profile.fpDisplayName ?? '',
      fpuBio: profile.fpBio ?? '',
      fpuCity: profile.fpCity ?? '',
      fpuFavoriteGenreIds: profile.fpFavoriteGenreIds ?? [],
      fpuAvatarUrl: profile.fpAvatarUrl ?? '',
    };
  }, [enabled, profileQuery.data, profileQuery.isSuccess, viewerId]);
  const {
    draft: profileDraft, setDraft: setProfileDraft, ready: profileReady,
    acknowledgeSave, isCurrentOwner,
  } = useOwnedProfileDraft<FanProfileUpdate>({
    ownerId: enabled ? viewerId : null, baseline, empty: emptyFanProfileDraft,
  });

  // A photo saved elsewhere (the shell prompt) must reach an open draft too:
  // the draft ignores new baselines while it has unsaved edits, and saving it
  // would otherwise send the old, empty photo back.
  const serverPhoto = baseline?.fpuAvatarUrl;
  const lastServerPhoto = useRef<{ owner: number | null; photo: string } | null>(null);
  useEffect(() => {
    if (serverPhoto === undefined) return;
    const previous = lastServerPhoto.current;
    lastServerPhoto.current = { owner: viewerId, photo: serverPhoto };
    if (previous?.owner !== viewerId || previous.photo === serverPhoto) return;
    if (!isCurrentOwner()) return;
    setProfileDraft((prev) => (prev.fpuAvatarUrl === serverPhoto ? prev : { ...prev, fpuAvatarUrl: serverPhoto }));
  }, [serverPhoto, viewerId, isCurrentOwner, setProfileDraft]);

  const updateProfileMutation = useMutation({
    mutationFn: (request: {
      profile: FanProfileUpdate;
      ownerId: number;
      isCurrentOwner: () => boolean;
      acknowledgeSave: (profile: FanProfileUpdate) => void;
    }) => {
      if (!request.isCurrentOwner()) throw new Error('Vuelve a cargar tu perfil antes de guardar.');
      return Fans.updateProfile(request.profile);
    },
    onSuccess: (_profile, request) => {
      void qc.invalidateQueries({ queryKey: ['fan-profile', request.ownerId] });
      if (!request.isCurrentOwner()) return;
      request.acknowledgeSave(request.profile);
      onProfileSaved?.(request.profile);
    },
  });

  const saveProfile = () => {
    if (!profileReady || !isCurrentOwner() || !viewerId || updateProfileMutation.isPending) return;
    updateProfileMutation.mutate({ profile: profileDraft, ownerId: viewerId, isCurrentOwner, acknowledgeSave });
  };

  // The photo dialog already stored the photo: show it everywhere and keep
  // any unsaved edits in the form.
  const applySavedPhoto = (profile: FanProfileDTO) => {
    if (!viewerId || profile.fpArtistId !== viewerId || !isCurrentOwner()) return;
    qc.setQueryData(['fan-profile', viewerId], profile);
    setProfileDraft((prev) => ({ ...prev, fpuAvatarUrl: profile.fpAvatarUrl ?? '' }));
  };

  return {
    applySavedPhoto,
    profileDraft,
    profileQuery,
    profileReady,
    saveProfile,
    setProfileDraft,
    updateProfileMutation,
  };
}
